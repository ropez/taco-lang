use std::{
    collections::{HashMap, HashSet},
    fmt::{self, Display},
    sync::Arc,
};

use async_lock::{Mutex, RwLock};

use crate::{
    error::{TypeError, TypeErrorKind, TypeResult},
    fmt::fmt_tuple,
    ident::Ident,
    lexer::{Loc, Src},
    parser::{
        ArgumentExpression, Assignee, CallExpression, Expression, Function, Literal, MatchArm,
        MatchPattern, MatchPatternItem, Statement,
    },
    pattern_matching::{resolve_tuple_patterns, validate_patterns},
    runtime::Runtime,
    script_type::{FunctionType, ScriptFunction, ScriptType, TupleItemType, TupleType},
    stdlib,
    type_scope::{TypeDefinition, TypeScope, TypeValidator},
};

#[derive(Debug, Clone)]
pub(crate) struct ArgumentExpressionType {
    pub(crate) name: Option<Ident>,
    pub(crate) value: Src<ScriptType>,
}

impl Display for Src<Vec<ArgumentExpressionType>> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        fmt_tuple(f, self.iter().map(|a| (a.name.clone(), &*a.value)))
    }
}

pub(crate) struct Scope {
    locals: HashMap<Ident, ScriptType>,
    lookup: HashMap<Ident, Loc>,

    // Special case for functions declared in the current scope.
    //
    // In order to call a function 'b' from inside a function 'a', if 'a' is declared before 'b' in
    // the block, we need to "update" the scope of 'a', so that it contains 'b' with fully
    // evaluated scope when 'a' is called. This is solved by having this map shared between all
    // functions in the current scope.
    local_functions: Arc<RwLock<HashMap<Ident, ScriptFunction>>>,

    pub(crate) types: TypeScope,
    allowed_return_type: Option<ScriptType>,
    arguments: TupleType,
}

// Override clone to exclude local_functions
impl Clone for Scope {
    fn clone(&self) -> Self {
        Self {
            locals: self.locals.clone(),
            lookup: self.lookup.clone(),
            types: self.types.clone(),
            allowed_return_type: self.allowed_return_type.clone(),
            arguments: self.arguments.clone(),
            local_functions: Default::default(),
        }
    }
}

impl Scope {
    fn new(runtime: &Runtime) -> Self {
        Self {
            locals: runtime.global_types.clone(),
            lookup: Default::default(),
            local_functions: Default::default(),
            types: TypeScope::new(runtime.types.clone()),
            allowed_return_type: None,
            arguments: TupleType::identity(),
        }
    }

    fn with_expected(&self, exp: impl Into<Option<ScriptType>>) -> Self {
        Self {
            types: self.types.with_expected(exp),
            ..self.clone()
        }
    }

    fn has_local(&self, name: &Ident) -> bool {
        self.locals.contains_key(name)
    }

    fn get_local(&self, name: &Ident) -> Option<&ScriptType> {
        self.locals.get(name)
    }

    pub(crate) fn lookup_local(&self, name: &Ident) -> Option<Src<ScriptType>> {
        self.locals
            .get(name)
            .and_then(|t| self.lookup.get(name).map(|l| Src::new(t.clone(), *l)))
    }

    // XXX Maybe this should simple take Src<Ident>
    pub(crate) fn set_local(&mut self, name: impl Into<Ident>, value: ScriptType, loc: Loc) {
        let name = name.into();
        // Make sure we never assign a type to '_'
        if name.as_str() != "_" {
            self.locals.insert(name.clone(), value);
            self.lookup.insert(name, loc);
        }
    }

    fn get_local_functions(&self) -> Vec<ScriptFunction> {
        let handle = self.local_functions.read_blocking();
        handle.values().cloned().collect()
    }

    fn track_local_function(&self, name: impl Into<Ident>, fun: ScriptFunction) {
        let mut handle = self.local_functions.write_blocking();

        handle.insert(name.into(), fun);
    }

    pub fn capture(&self) -> Scope {
        Self {
            locals: self.locals.clone(),
            lookup: self.lookup.clone(),
            types: self.types.clone(),
            local_functions: self.local_functions.clone(),
            arguments: Default::default(),
            allowed_return_type: None,
        }
    }
}

impl fmt::Debug for Scope {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Scope").finish()
    }
}

#[derive(Debug)]
struct ReturnType {
    typ: Src<ScriptType>,
    is_explicit: bool,
}

impl ReturnType {
    fn implicit(typ: Src<ScriptType>) -> Self {
        Self {
            typ,
            is_explicit: false,
        }
    }

    fn explicit(typ: Src<ScriptType>) -> Self {
        Self {
            typ,
            is_explicit: true,
        }
    }

    fn into_opt(self) -> Self {
        Self {
            typ: Src::new(
                ScriptType::Opt(Box::new(ScriptType::clone(&self.typ))),
                self.typ.loc,
            ),
            ..self
        }
    }
}

pub struct Validator {
    runtime: Runtime,

    // Keep track of which function bodies have been visited (evaluated).
    // This is needed to be able to lazily evaluate functions when first called, while making sure
    // we don't recursively evaluate recursive/cyclic call chains.
    //
    // It contains raw pointers to parsed functions.
    visited_blocks: Mutex<HashSet<*const Function>>,

    errors: Vec<TypeError>,
}

impl Validator {
    pub(crate) fn new(runtime: Runtime) -> Self {
        Self {
            runtime,
            visited_blocks: Default::default(),
            errors: Default::default(),
        }
    }

    pub(crate) fn global_scope(&self) -> Scope {
        Scope::new(&self.runtime)
    }

    pub fn validate(&mut self, ast: &[Statement]) -> Vec<TypeError> {
        self.validate_block(ast, self.global_scope());
        self.errors.clone()
    }

    fn validate_block(&mut self, ast: &[Statement], mut scope: Scope) -> Option<ReturnType> {
        let mut last_return = None;
        for node in ast {
            last_return = match self.eval_statement(node, &mut scope) {
                Ok(ret) => ret,
                Err(err) => {
                    self.emit_err(err);
                    None
                }
            };
        }

        // Ensure all local functions are evaluated (even if never called)
        for fun in &scope.get_local_functions() {
            if let Err(err) = self.eval_function_body(fun) {
                self.emit_err(err);
            }
        }

        match last_return {
            Some(r) if r.is_explicit => Some(r),
            Some(r) if ast.len() == 1 => Some(r),
            _ => None,
        }
    }

    // XXX Not sure yet if we need ReturnType in LSP
    pub(crate) fn eval_single_statement(
        &mut self,
        node: &Statement,
        scope: &mut Scope,
    ) -> TypeResult<()> {
        self.eval_statement(node, scope)?;
        Ok(())
    }

    fn eval_statement(
        &mut self,
        node: &Statement,
        scope: &mut Scope,
    ) -> TypeResult<Option<ReturnType>> {
        let mut return_type = None;

        match node {
            Statement::Assignment { assignee, value } => {
                let typ = self.validate_expr(value, scope)?;
                self.validate_assignment(assignee, &typ, scope);
            }
            Statement::FunctionDefinition { prefix, name, fun } => {
                let ident = match prefix {
                    Some(prefix) => Ident::qualified_name(prefix, name),
                    None => name.cloned(),
                };

                let type_scope = scope.types.resolve_self_type(prefix).unwrap_or_else(|err| {
                    self.emit_err(err);
                    scope.types.with_self_type(ScriptType::Unknown)
                });
                let function = ScriptFunction {
                    function: self.eval_function_signature(fun, &type_scope)?,
                    source: Arc::clone(fun),
                    captured_scope: Arc::new(scope.capture()),
                    is_bound: false,
                };

                if scope.has_local(&ident) {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::FunctionAlreadyDefined(ident)).at(name.loc),
                    );
                } else {
                    scope.track_local_function(&ident, function.clone());
                    scope.set_local(&ident, ScriptType::ScriptFunction(function), name.loc);
                }
            }
            Statement::Rec(rec) => {
                let mut tv = TypeValidator::new();
                scope
                    .types
                    .insert(rec.name.as_ref(), tv.eval_rec(rec, &scope.types));
                self.collect_errors(tv);
            }
            Statement::Union(def) => {
                let mut tv = TypeValidator::new();
                scope
                    .types
                    .insert(def.name.as_ref(), tv.eval_union(def, &scope.types));
                self.collect_errors(tv);
            }
            Statement::Enum(def) => {
                let mut tv = TypeValidator::new();
                scope
                    .types
                    .insert(def.name.as_ref(), tv.eval_enum(def, &scope.types));
                self.collect_errors(tv);
            }
            Statement::Iteration {
                assignee,
                iterable,
                body,
            } => {
                let inner_scope = self.eval_iteration_expr(assignee, iterable, scope);

                self.validate_block(body, inner_scope);
            }
            Statement::While { cond, body } => {
                let inner_scope = self.eval_condition_expr(cond, scope)?;
                self.validate_block(body, inner_scope);
            }
            Statement::Condition {
                cond,
                body,
                else_body,
            } => {
                let inner_scope = self.eval_condition_expr(cond, scope)?;

                return_type =
                    self.eval_conditional_body(body, else_body, inner_scope, scope.clone())?;
            }
            Statement::IfIn {
                assignee,
                value,
                body,
                else_body,
            } => {
                let opt_typ = self.validate_expr(value, scope)?;
                if let ScriptType::Opt(typ) = opt_typ {
                    let mut inner_scope = scope.clone();
                    self.validate_assignment(assignee, &typ, &mut inner_scope);

                    return_type =
                        self.eval_conditional_body(body, else_body, inner_scope, scope.clone())?;
                } else {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidQuestion(opt_typ)).at(value.loc),
                    );
                }
            }
            Statement::WhileIn {
                assignee,
                value,
                body,
            } => {
                let opt_typ = self.validate_expr(value, scope)?;
                let inner_typ = opt_typ.flatten();

                let mut inner_scope = scope.clone();
                self.validate_assignment(assignee, inner_typ, &mut inner_scope);
                self.validate_block(body, inner_scope);
            }
            Statement::Spawn { body } => {
                #[cfg(not(feature = "pipe"))]
                // XXX Missing location for spawn statement
                self.emit_err(TypeError::new(TypeErrorKind::InvalidExpression));

                let mut inner_scope = scope.clone();
                inner_scope.allowed_return_type = None;
                self.validate_block(body, inner_scope);
            }
            Statement::Expression(expr) => {
                let typ = self.validate_expr(expr, scope)?;

                return_type = Some(ReturnType::implicit(Src::new(typ, expr.loc)));
            }
            Statement::Return(expr) => {
                if let Some(expr) = expr {
                    let typ = self.validate_expr(expr, scope)?;
                    match &scope.allowed_return_type {
                        None => {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidReturnType {
                                    expected: ScriptType::identity(),
                                    actual: typ.clone(),
                                })
                                .at(expr.loc),
                            );
                        }
                        Some(r) => {
                            if !r.accepts(&typ) {
                                self.emit_err(
                                    TypeError::new(TypeErrorKind::InvalidReturnType {
                                        expected: r.clone(),
                                        actual: typ.clone(),
                                    })
                                    .at(expr.loc),
                                );
                            }
                        }
                    }

                    return_type = Some(ReturnType::explicit(Src::new(typ, expr.loc)));
                } else {
                    match &scope.allowed_return_type {
                        None => {}
                        Some(ScriptType::Opt(_)) => {}
                        Some(_) => {
                            // XXX Missing location of statement with no expression
                            self.emit_err(TypeError::new(TypeErrorKind::MissingReturnStatement));
                        }
                    }

                    // "explicit none" return type??
                }
            }
            Statement::Assert(expr) => {
                let typ = self.validate_expr(expr, scope)?;
                if !matches!(typ, ScriptType::Bool) {
                    self.emit_err(TypeError::expected_bool(typ).at(expr.loc));
                }
            }
            Statement::Break => {}    // XXX Not allowed outside loop
            Statement::Continue => {} // XXX Not allowed outside loop
        };

        Ok(return_type)
    }

    pub(crate) fn eval_expr(
        &mut self,
        expr: &Src<Expression>,
        scope: &Scope,
    ) -> TypeResult<Src<ScriptType>> {
        let typ = self.validate_expr(expr, scope)?;
        Ok(Src::new(typ, expr.loc))
    }

    fn validate_expr(&mut self, expr: &Src<Expression>, scope: &Scope) -> TypeResult<ScriptType> {
        match expr.as_ref() {
            Expression::Literal(literal) => match literal {
                Literal::True => Ok(ScriptType::Bool),
                Literal::False => Ok(ScriptType::Bool),
                Literal::Int(_) => Ok(ScriptType::Int),
                Literal::Char(_) => Ok(ScriptType::Char),
                Literal::Str(_) => Ok(ScriptType::Str),
            },
            Expression::Arguments => Ok(ScriptType::Tuple(scope.arguments.clone())),
            Expression::String(parts) => {
                for part in parts {
                    let typ = self.validate_expr(part, scope)?;
                    match &typ {
                        ScriptType::Opt(t) => {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidArgumentType {
                                    expected: *t.clone(),
                                    actual: typ,
                                })
                                .at(part.loc),
                            );
                        }
                        ScriptType::Native(_) => {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidArgument {
                                    expected: "printable value".into(),
                                    actual: typ,
                                })
                                .at(part.loc),
                            );
                        }
                        _ => (),
                    }
                }
                Ok(ScriptType::Str)
            }
            Expression::List(expressions) => {
                let types = expressions
                    .iter()
                    .map(|i| self.eval_expr(i, scope))
                    .collect::<TypeResult<Vec<_>>>()?;

                if let Some(inner_type) = self.most_specific_type(&types) {
                    Ok(ScriptType::list_of(inner_type.cloned()))
                } else {
                    Ok(ScriptType::EmptyList)
                }
            }
            Expression::Tuple(args) => {
                let tuple = self.eval_tuple(args, scope)?;

                Ok(ScriptType::Tuple(tuple))
            }
            Expression::Ref(ident) => {
                if let Some(value) = scope.get_local(ident) {
                    Ok(value.clone())
                } else if let Some(typ) = scope.types.get(ident) {
                    match typ {
                        TypeDefinition::RecDefinition(rec) => {
                            // XXX Returning record as function up-front
                            // Should probably return a record type instead,
                            // and provide something like ScriptType::as_callable()
                            let ret = ScriptType::RecInstance(Arc::clone(rec));
                            Ok(ScriptType::Function(FunctionType::new(
                                rec.params.clone(),
                                ret,
                            )))
                        }
                        _ => {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidExpression).at(expr.loc),
                            );
                            Ok(ScriptType::Unknown)
                        }
                    }
                } else {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::UndefinedReference(ident.cloned()))
                            .at(expr.loc),
                    );

                    // We registered an error, we can continue looking for more errors,
                    // but the type of this expression is unknown
                    Ok(ScriptType::Unknown)
                }
            }
            Expression::PrefixedName(prefix, name) => match scope.types.get(prefix) {
                Some(typedef) => {
                    let qualified_name = Ident::qualified_name(prefix, name);
                    if let Some(value) = scope.get_local(&qualified_name) {
                        Ok(value.clone())
                    } else if let Some(m) = self.runtime.get_type_method(name) {
                        Ok(ScriptType::NativeTypeMethodBound(
                            m,
                            TypeDefinition::clone(typedef),
                        ))
                    } else if let TypeDefinition::UnionDefinition(def) = typedef {
                        if let Some((_, var)) = def.find_variant(name) {
                            if let Some(params) = &var.params {
                                Ok(ScriptType::UnionVariant {
                                    def: Arc::clone(def),
                                    params: params.clone(),
                                })
                            } else {
                                Ok(ScriptType::UnionInstance(Arc::clone(def)))
                            }
                        } else {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::UndefinedVariant {
                                    type_name: def.name.cloned(),
                                    variant_name: name.cloned(),
                                })
                                .at(expr.loc),
                            );

                            // Don't know if the user meant to use a variant with params (callable),
                            // or without (instance) here. Let's just go with unknown!
                            Ok(ScriptType::Unknown)
                        }
                    } else if let TypeDefinition::EnumDefinition(def) = typedef {
                        if def.find_value(name).is_none() {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::UndefinedVariant {
                                    type_name: def.name.cloned(),
                                    variant_name: name.cloned(),
                                })
                                .at(expr.loc),
                            );
                        }
                        Ok(ScriptType::EnumInstance(Arc::clone(def)))
                    } else {
                        self.emit_err(
                            TypeError::new(TypeErrorKind::UndefinedMethod {
                                type_name: prefix.cloned(),
                                method_name: name.cloned(),
                            })
                            .at(expr.loc),
                        );
                        Ok(ScriptType::Unknown)
                    }
                }
                None => {
                    // XXX Little bit hackish to re-combine the full name like this
                    let qualified_name = Ident::qualified_name(prefix, name);
                    if let Some(value) = scope.get_local(&qualified_name) {
                        Ok(value.clone())
                    } else {
                        self.emit_err(
                            TypeError::new(TypeErrorKind::UndefinedReference(qualified_name))
                                .at(expr.loc),
                        );
                        Ok(ScriptType::Unknown)
                    }
                }
            },
            Expression::Access { subject, key } => {
                let subject = self.validate_expr(subject, scope)?;
                if let Some(tuple) = subject.as_tuple()
                    && let Some(item) = tuple.get_named(key.as_ref())
                {
                    return Ok(item.clone());
                }

                if let Some(method) = self.runtime.lookup_type_method(&subject, key) {
                    Ok(ScriptType::NativeMethodBound(method, subject.into()))
                } else {
                    let prefix = match &subject {
                        ScriptType::RecInstance(def) => Some(Ident::clone(&def.name)),
                        ScriptType::UnionInstance(def) => Some(Ident::clone(&def.name)),
                        _ => None,
                    };

                    if let Some(prefix) = &prefix {
                        let qualified_name = Ident::qualified_name(prefix, key);
                        if let Some(local) = scope.get_local(&qualified_name) {
                            if let ScriptType::ScriptFunction(f) = local {
                                if let Some(first) = f.function.params.items().first() {
                                    if first.value.accepts(&subject) {
                                        return Ok(ScriptType::ScriptFunction(f.to_bound()));
                                    } else {
                                        // XXX Refactor to a single else block
                                    }
                                } else {
                                    // XXX Custom validation error for calling a static
                                    // function as a method
                                }
                            } else {
                                panic!("Expected a script function here");
                            }
                        }
                    }

                    self.emit_err(
                        TypeError::new(TypeErrorKind::UndefinedAttribute {
                            subject,
                            attr_name: key.cloned(),
                        })
                        .at(key.loc),
                    );
                    Ok(ScriptType::Unknown)
                }
            }
            Expression::Function(fun) => {
                let fun = self.eval_function_expr(fun, scope)?;
                Ok(ScriptType::Function(fun))
            }
            Expression::LogicNot(expr) => {
                let typ = self.validate_expr(expr, scope)?;
                if !ScriptType::Bool.accepts(&typ) {
                    self.emit_err(TypeError::expected_bool(typ).at(expr.loc));
                }
                Ok(ScriptType::Bool)
            }
            Expression::Equal(lhs, rhs) | Expression::NotEqual(lhs, rhs) => {
                let l = self.validate_expr(lhs, scope)?;
                let r = self.validate_expr(rhs, scope)?;

                if !(l.accepts(&r) || r.accepts(&l)) {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidArgumentType {
                            expected: l,
                            actual: r,
                        })
                        .at(rhs.loc),
                    );
                }

                Ok(ScriptType::Bool)
            }
            #[cfg(feature = "pipe")]
            Expression::Pipe(lhs, rhs) => {
                use crate::native::NativeTypeRef;

                let l = self.validate_expr(lhs, scope)?;
                let r = self.validate_expr(rhs, scope)?;

                let src = l
                    .as_readable()
                    .ok_or_else(|| TypeError::invalid_argument("readable", l.clone()))
                    .map_err(|err| err.at(lhs.loc))?;
                let dst = r
                    .as_writable()
                    .ok_or_else(|| TypeError::invalid_argument("writable", r.clone()))
                    .map_err(|err| err.at(rhs.loc))?;
                if !dst.accepts(&src) {
                    self.emit_err(TypeError::expected_type(dst, src).at(expr.loc)); // XXX Needs pipe error
                }

                let pipe = stdlib::pipe::PipeType::new(l.as_writable(), r.as_readable());

                Ok(ScriptType::Native(NativeTypeRef::from(pipe)))
            }
            #[cfg(not(feature = "pipe"))]
            Expression::Pipe(_, _) => {
                self.emit_err(TypeError::new(TypeErrorKind::InvalidExpression).at(expr.loc));
                Ok(ScriptType::Unknown)
            }
            Expression::LogicAnd(lhs, rhs) | Expression::LogicOr(lhs, rhs) => {
                let l = self.validate_expr(lhs, scope)?;
                let r = self.validate_expr(rhs, scope)?;

                if !ScriptType::Bool.accepts(&l) {
                    self.emit_err(TypeError::expected_bool(l).at(lhs.loc));
                }
                if !ScriptType::Bool.accepts(&r) {
                    self.emit_err(TypeError::expected_bool(r).at(rhs.loc));
                }

                Ok(ScriptType::Bool)
            }
            Expression::LessThan(lhs, rhs)
            | Expression::GreaterThan(lhs, rhs)
            | Expression::LessOrEqual(lhs, rhs)
            | Expression::GreaterOrEqual(lhs, rhs) => {
                let l = self.validate_expr(lhs, scope)?;
                let r = self.validate_expr(rhs, scope)?;

                if !ScriptType::Int.accepts(&l) {
                    self.emit_err(TypeError::expected_number(l).at(lhs.loc));
                }
                if !ScriptType::Int.accepts(&r) {
                    self.emit_err(TypeError::expected_number(r).at(rhs.loc));
                }

                Ok(ScriptType::Bool)
            }
            Expression::Matches(lhs, pattern) => {
                let expr_type = self.eval_expr(lhs, scope)?;

                self.eval_match_pattern(pattern, &expr_type, &mut scope.clone())?;

                Ok(ScriptType::Bool)
            }
            Expression::Range(lhs, rhs) => {
                let l = self.validate_expr(lhs, scope)?;
                let r = self.validate_expr(rhs, scope)?;

                if !ScriptType::Int.accepts(&l) {
                    self.emit_err(TypeError::expected_number(l).at(lhs.loc));
                }
                if !ScriptType::Int.accepts(&r) {
                    self.emit_err(TypeError::expected_number(r).at(rhs.loc));
                }

                Ok(ScriptType::Range)
            }
            Expression::Negate(expr) => {
                let typ = self.validate_expr(expr, scope)?;
                if !ScriptType::Int.accepts(&typ) {
                    self.emit_err(TypeError::expected_number(typ.clone()).at(expr.loc));
                }
                Ok(typ)
            }
            Expression::Addition(lhs, rhs) => self.validate_arithmetic(lhs, rhs, scope),
            Expression::Subtraction(lhs, rhs) => self.validate_arithmetic(lhs, rhs, scope),
            Expression::Multiplication(lhs, rhs) => self.validate_arithmetic(lhs, rhs, scope),
            Expression::Division(lhs, rhs) => self.validate_arithmetic(lhs, rhs, scope),
            Expression::Modulo(lhs, rhs) => self.validate_arithmetic(lhs, rhs, scope),
            Expression::Try(expr) => {
                let expr_type = self.validate_expr(expr, scope)?;
                Ok(self.eval_question(expr_type, expr.loc, scope))
            }
            Expression::Unwrap(inner) => {
                let inner_typ = self.validate_expr(inner, scope)?;
                match inner_typ {
                    ScriptType::Opt(inner) => Ok(*inner),
                    ScriptType::Fallible(inner, _) => Ok(*inner),
                    ScriptType::List(ref item_type) => match item_type.as_ref() {
                        ScriptType::Opt(inner) => Ok(ScriptType::List(inner.clone())),
                        ScriptType::Fallible(inner, _) => Ok(ScriptType::List(inner.clone())),
                        _ => {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidQuestion(inner_typ))
                                    .at(inner.loc),
                            );
                            Ok(ScriptType::Unknown)
                        }
                    },
                    _ => {
                        self.emit_err(
                            TypeError::new(TypeErrorKind::InvalidQuestion(inner_typ)).at(inner.loc),
                        );
                        Ok(ScriptType::Unknown)
                    }
                }
            }
            Expression::Coalesce(lhs, rhs) => {
                let lhs_typ = self.validate_expr(lhs, scope)?;
                let rhs_typ = self.validate_expr(rhs, scope)?;
                match lhs_typ {
                    ScriptType::Opt(inner) => {
                        if !inner.accepts(&rhs_typ) {
                            self.emit_err(
                                TypeError::new(TypeErrorKind::InvalidArgumentType {
                                    expected: inner.as_ref().clone(),
                                    actual: rhs_typ,
                                })
                                .at(rhs.loc),
                            );
                            return Ok(ScriptType::Unknown);
                        }
                        Ok(rhs_typ)
                    }
                    _ => {
                        self.emit_err(
                            TypeError::new(TypeErrorKind::InvalidCoalesce(lhs_typ)).at(lhs.loc),
                        );
                        Ok(ScriptType::Unknown)
                    }
                }
            }
            Expression::Call { subject, arguments } => {
                self.eval_call_expr(subject, arguments, scope)
            }
            Expression::Match {
                expr: match_expr,
                arms,
                is_opt,
            } => {
                let expr_type = self.eval_expr(match_expr, scope)?;

                let patterns: Vec<_> = arms.iter().map(|a| a.pattern.as_ref()).collect();
                let is_exhausted = validate_patterns(&expr_type, &patterns)
                    .map_err(|err| err.at(match_expr.loc))?;

                if !is_exhausted && !is_opt {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::PatternNotExhausted(ScriptType::clone(
                            &expr_type,
                        )))
                        .at(match_expr.loc),
                    );
                }

                let types = arms
                    .iter()
                    .map(|a| self.eval_match_arm(a, &expr_type, scope))
                    .collect::<TypeResult<Vec<_>>>()?;

                let arms_type = self.most_specific_type(&types);

                match arms_type.map(|t| t.into_inner()) {
                    Some(t) => Ok(if *is_opt {
                        ScriptType::Opt(t.into())
                    } else {
                        t
                    }),
                    None => {
                        self.emit_err(TypeError::new(TypeErrorKind::EmptyList).at(expr.loc));
                        Ok(ScriptType::Unknown)
                    }
                }
            }
        }
        .map_err(|err| err.at(expr.loc))
    }

    pub(crate) fn eval_iteration_expr(
        &mut self,
        assignee: &Src<Assignee>,
        iterable: &Src<Expression>,
        scope: &Scope,
    ) -> Scope {
        let iterable_typ = self
            .validate_expr(iterable, scope)
            .unwrap_or(ScriptType::Unknown);

        let typ = match iterable_typ {
            ScriptType::EmptyList => {
                self.emit_err(TypeError::new(TypeErrorKind::EmptyList).at(iterable.loc));
                ScriptType::Unknown
            }
            ScriptType::List(inner) => ScriptType::clone(&inner),
            ScriptType::Range => ScriptType::Int,
            ScriptType::Native(ref ext) => {
                if let Some(inner) = ext.as_readable() {
                    inner
                } else {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidIterable(iterable_typ))
                            .at(iterable.loc),
                    );
                    ScriptType::Unknown
                }
            }
            ScriptType::Unknown => ScriptType::Unknown, // Avoid double error
            _ => {
                self.emit_err(
                    TypeError::new(TypeErrorKind::InvalidIterable(iterable_typ)).at(iterable.loc),
                );
                ScriptType::Unknown
            }
        };

        let mut inner_scope = scope.clone();

        self.validate_assignment(assignee, &typ, &mut inner_scope);

        inner_scope
    }

    fn eval_question(&mut self, expr_type: ScriptType, loc: Loc, scope: &Scope) -> ScriptType {
        match expr_type {
            ScriptType::Opt(inner) => {
                if let Some(ScriptType::Opt(_)) = &scope.allowed_return_type {
                } else {
                    self.emit_err(TypeError::new(TypeErrorKind::TryNotAllowed).at(loc));
                }
                *inner
            }
            ScriptType::Fallible(inner_value, inner_error) => {
                if let Some(ScriptType::Fallible(_, exp)) = &scope.allowed_return_type {
                    if exp.accepts(&inner_error) {
                    } else {
                        self.emit_err(
                            TypeError::expected_type(
                                ScriptType::clone(exp),
                                ScriptType::clone(&inner_error),
                            )
                            .at(loc),
                        );
                    }
                } else {
                    self.emit_err(TypeError::new(TypeErrorKind::TryNotAllowed).at(loc));
                }
                *inner_value
            }
            ScriptType::List(ref item_type) => match item_type.as_ref() {
                ScriptType::Opt(inner) => {
                    if let Some(ScriptType::Opt(_)) = &scope.allowed_return_type {
                    } else {
                        self.emit_err(TypeError::new(TypeErrorKind::TryNotAllowed).at(loc));
                    }
                    ScriptType::List(inner.clone())
                }
                ScriptType::Fallible(inner_value, inner_error) => {
                    if let Some(ScriptType::Fallible(_, exp)) = &scope.allowed_return_type {
                        if exp.accepts(inner_error) {
                        } else {
                            self.emit_err(
                                TypeError::expected_type(
                                    ScriptType::clone(exp),
                                    ScriptType::clone(inner_error),
                                )
                                .at(loc),
                            );
                        }
                    } else {
                        self.emit_err(TypeError::new(TypeErrorKind::TryNotAllowed));
                    }
                    ScriptType::List(inner_value.clone())
                }
                _ => {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidQuestion(expr_type)).at(loc),
                    );
                    ScriptType::Unknown
                }
            },
            _ => {
                self.emit_err(TypeError::new(TypeErrorKind::InvalidQuestion(expr_type)).at(loc));
                ScriptType::Unknown
            }
        }
    }

    pub(crate) fn eval_function_signature(
        &mut self,
        fun: &Arc<Function>,
        type_scope: &TypeScope,
    ) -> TypeResult<Arc<FunctionType>> {
        let mut tv = TypeValidator::new();
        let params = tv.eval_params(&fun.params, type_scope);
        let declared_type = fun
            .type_expr
            .as_ref()
            .map(|expr| tv.eval_type_expr(expr, type_scope));

        self.collect_errors(tv);

        let ret = declared_type.unwrap_or(ScriptType::identity());

        Ok(FunctionType::new(params, ret))
    }

    fn eval_function_expr(
        &mut self,
        fun: &Arc<Function>,
        scope: &Scope,
    ) -> TypeResult<Arc<FunctionType>> {
        let mut tv = TypeValidator::new();
        let params = tv.eval_params(&fun.params, &scope.types);
        let declared_type = fun
            .type_expr
            .as_ref()
            .map(|expr| tv.eval_type_expr(expr, &scope.types));

        self.collect_errors(tv);

        let mut inner = scope.clone();
        for par in params.items() {
            if let Some(name) = &par.name {
                inner.set_local(name.cloned(), par.value.clone(), name.loc);
            }
        }
        inner.arguments = params.clone();
        inner.allowed_return_type = declared_type.clone();

        let found_ret_type = self.validate_block(&fun.body, inner.clone());
        let found_type = found_ret_type
            .as_ref()
            .map(|r| ScriptType::clone(&r.typ))
            .unwrap_or(ScriptType::identity());
        if let Some(typ) = &declared_type
            && !typ.accepts(&found_type)
        {
            let loc = fun.type_expr.as_ref().map(|t| t.loc);
            if found_ret_type.is_some() {
                // XXX Show this error only if implicit.
                // If explicit, we already showed it. We could add something like "declared here".
                self.emit_err(
                    TypeError::new(TypeErrorKind::InvalidReturnType {
                        expected: typ.clone(),
                        actual: found_type.clone(),
                    })
                    .at(loc),
                );
            } else {
                let loc = fun.type_expr.as_ref().map(|t| t.loc);
                self.emit_err(TypeError::new(TypeErrorKind::MissingReturnStatement).at(loc));
            }
        }
        let ret = match (declared_type, found_type) {
            (Some(r), _) => r,
            (None, r) => r,
        };

        Ok(FunctionType::new(params, ret))
    }

    fn eval_function_body(&mut self, fun: &ScriptFunction) -> TypeResult<()> {
        if self.check_and_set_visited(&fun.source) {
            return Ok(());
        }

        let declared_type = ScriptType::clone(&fun.function.ret);

        let mut inner = Scope::clone(&fun.captured_scope);

        // Sync for copying shared function references to inner scope
        {
            let functions = fun.captured_scope.local_functions.read_blocking();

            for (name, f) in functions.iter() {
                // XXX FIXME 'function.name' must be Src
                let loc = Loc::void();
                inner.set_local(name, ScriptType::ScriptFunction(f.clone()), loc);
            }
        }

        for par in fun.function.params.items() {
            if let Some(name) = &par.name {
                inner.set_local(name.cloned(), par.value.clone(), name.loc);
            }
        }
        inner.arguments = fun.function.params.clone();
        inner.allowed_return_type = Some(declared_type.clone());
        let found_ret_type = self.validate_block(&fun.source.body, inner.clone());
        let found_type = found_ret_type
            .as_ref()
            .map(|r| ScriptType::clone(&r.typ))
            .unwrap_or(ScriptType::identity());

        if !declared_type.accepts(&found_type) {
            let loc = fun.source.type_expr.as_ref().map(|t| t.loc);
            if found_ret_type.is_some() {
                // XXX Show this error only if implicit.
                // If explicit, we already showed it. We could add something like "declared here".
                self.emit_err(
                    TypeError::new(TypeErrorKind::InvalidReturnType {
                        expected: declared_type.clone(),
                        actual: found_type,
                    })
                    .at(loc),
                );
            } else {
                let loc = fun.source.type_expr.as_ref().map(|t| t.loc);
                self.emit_err(TypeError::new(TypeErrorKind::MissingReturnStatement).at(loc));
            }
        }

        Ok(())
    }

    fn check_and_set_visited(&self, source: &Arc<Function>) -> bool {
        let ptr = Arc::as_ptr(source);
        let mut visited = self.visited_blocks.lock_blocking();
        if visited.contains(&ptr) {
            true
        } else {
            visited.insert(ptr);
            false
        }
    }

    fn eval_call_expr(
        &mut self,
        subject: &Src<Expression>,
        arguments: &CallExpression,
        scope: &Scope,
    ) -> TypeResult<ScriptType> {
        let subject = self.eval_expr(subject, scope)?;

        if let ScriptType::ScriptFunction(f) = subject.as_ref() {
            self.eval_function_body(f)?;
        }

        if let ScriptType::NativeFunction(_) = subject.as_ref() {
            let args = match arguments {
                CallExpression::Inline(inline) => self.eval_tuple(inline, scope)?,
                CallExpression::Destructure(src) => {
                    let t = self.eval_expr(src, scope)?;
                    if let ScriptType::Tuple(tuple) = t.as_ref() {
                        tuple.clone()
                    } else {
                        self.emit_err(
                            TypeError::new(TypeErrorKind::InvalidDestructure(t.cloned()))
                                .at(src.loc),
                        );
                        TupleType::identity()
                    }
                }
                CallExpression::DestructureImplicit(_) => scope.arguments.clone(),
            };

            // XXX Native functions don't support pointing out specifically which
            // argument failed validation. We don't pass "Loc" to NativeFunction trait.

            let params = subject.as_callable_params(&args)?;

            // Extensions can validate args, or just return expected args, for validation here
            self.validate_arguments(&params, arguments, scope)?;

            // XXX If extension always validated, we would only need this call
            let ret = subject.as_callable_ret(&args)?;

            Ok(ret)
        } else {
            // XXX For script functions, all validation must be done here
            // XXX Is the infer stuff really even needed for script?
            let params = subject.as_callable_params(&TupleType::identity())?;

            // XXX Change this to return arguments as a resolved TupleType, and remove all the
            // "infer by index" stuff
            let found_types = self.validate_arguments(&params, arguments, scope)?;

            let (arguments_inferred, complete) = apply_inferred_types_tuple(&params, &found_types)?;
            let ret = subject.as_callable_ret(&arguments_inferred)?;

            // XXX Fixes "bad" extensions returning Infer from return_type
            // let (ret, _) = apply_inferred_types(&ret, &found_types)?;

            if !complete {
                // if let CallExpression::Inline(args) = arguments {
                //     let as_tuple = self.eval_tuple(args, scope)?;
                //     eprintln!("Looked for {params} using {as_tuple}, and found: {found_types:?}");
                // }
                self.emit_err(TypeError::new(TypeErrorKind::TypeNotInferred));
            }

            Ok(ret)
        }
    }

    fn validate_arithmetic(
        &mut self,
        lhs: &Src<Expression>,
        rhs: &Src<Expression>,
        scope: &Scope,
    ) -> TypeResult<ScriptType> {
        let l = self.validate_expr(lhs, scope)?;
        let r = self.validate_expr(rhs, scope)?;

        if !ScriptType::Int.accepts(&l) {
            self.emit_err(TypeError::expected_number(l).at(lhs.loc));
        }
        if !ScriptType::Int.accepts(&r) {
            self.emit_err(TypeError::expected_number(r).at(rhs.loc));
        }

        Ok(ScriptType::Int)
    }

    fn eval_tuple(
        &mut self,
        arguments: &Src<Vec<ArgumentExpression>>,
        scope: &Scope,
    ) -> TypeResult<TupleType> {
        let items = arguments
            .iter()
            .map(|arg| {
                let value = self.eval_expr(&arg.expr, scope)?;
                Ok(TupleItemType::new(arg.name.clone(), value.into_inner()))
            })
            .collect::<TypeResult<Vec<_>>>()?;

        Ok(TupleType::new(items))
    }

    fn validate_arguments(
        &mut self,
        params: &TupleType,
        arguments: &CallExpression,
        scope: &Scope,
    ) -> TypeResult<HashMap<u16, ScriptType>> {
        let found_types = match arguments {
            CallExpression::Inline(arguments) => {
                self.validate_inline_args(params, arguments, scope)?
            }
            CallExpression::Destructure(expr) => {
                let t = self.eval_expr(expr, scope)?;
                let arg = ArgumentExpressionType {
                    name: None,
                    value: t.clone(),
                };
                let mut found_types = HashMap::new();
                self.validate_single_arg(
                    &ScriptType::Tuple(params.clone()),
                    &arg.value,
                    &mut found_types,
                )?;
                found_types
            }
            CallExpression::DestructureImplicit(loc) => {
                let typ = scope.arguments.clone();
                let arg = ArgumentExpressionType {
                    name: None,
                    value: Src::new(ScriptType::Tuple(typ), *loc),
                };
                let mut found_types = HashMap::new();
                self.validate_single_arg(
                    &ScriptType::Tuple(params.clone()),
                    &arg.value,
                    &mut found_types,
                )?;
                found_types
            }
        };
        Ok(found_types)
    }

    fn validate_inline_args(
        &mut self,
        formal: &TupleType,
        arguments: &Src<Vec<ArgumentExpression>>,
        scope: &Scope,
    ) -> TypeResult<HashMap<u16, ScriptType>> {
        // For each formal: If args contain named, take it, else take next unnamed
        let mut positional = arguments.iter().filter(|arg| arg.name.is_none());
        let mut found_types = HashMap::new();

        for par in formal.items() {
            let opt_arg = if let Some(name) = &par.name {
                arguments
                    .iter()
                    .find(|a| a.name.as_ref().map(|n| n.as_ref()) == Some(name))
                    .or_else(|| positional.next())
            } else {
                positional.next()
            };

            if let Some(arg) = opt_arg {
                let actual = self.eval_expr(&arg.expr, &scope.with_expected(par.value.clone()))?;
                self.validate_single_arg(&par.value, &actual, &mut found_types)?;
            } else if !par.value.is_optional() {
                let actual = self.eval_tuple(arguments, scope)?;
                self.emit_err(
                    TypeError::new(TypeErrorKind::MissingArgument {
                        name: par.name.as_ref().map(Src::cloned),
                        expected: formal.clone(),
                        actual,
                    })
                    .at(arguments.loc),
                );
            }
        }

        // Check for extra named args
        for arg in arguments.iter().filter_map(|arg| arg.name.as_ref()) {
            if !formal
                .items()
                .iter()
                .filter_map(|f| f.name.as_ref())
                .any(|n| n.as_ref() == arg.as_ref())
            {
                let actual = self.eval_tuple(arguments, scope)?;
                self.emit_err(
                    TypeError::new(TypeErrorKind::UnexpectedArgument {
                        expected: formal.clone(),
                        actual,
                    })
                    .at(arg.loc),
                );
            }
        }

        // Check for extra positional args
        if let Some(arg) = positional.next() {
            let actual = self.eval_tuple(arguments, scope)?;
            self.emit_err(
                TypeError::new(TypeErrorKind::UnexpectedArgument {
                    expected: formal.clone(),
                    actual,
                })
                .at(arg.name.as_ref().map(|n| n.loc).unwrap_or(arg.expr.loc)),
            );
        }

        Ok(found_types)
    }

    fn validate_single_arg(
        &mut self,
        formal: &ScriptType,
        actual: &Src<ScriptType>,
        found_types: &mut HashMap<u16, ScriptType>,
    ) -> TypeResult<()> {
        let (expected, _) = apply_inferred_types(formal, found_types)?;
        if !expected.accepts(actual) {
            self.emit_err(
                TypeError::new(TypeErrorKind::InvalidArgumentType {
                    expected: formal.clone(),
                    actual: actual.cloned(),
                })
                .at(actual.loc),
            );
        }
        found_types.extend(infer_types(&expected, actual)?);
        Ok(())
    }

    // Check that all the given types are "compatible", meaning that it's possible
    // to construct a [list] containing elements of these types. Return the element type
    // that such a list would have.
    // Locations are included for error formatting. The returned tuple contains
    // the location of the first found element with the returned type.
    fn most_specific_type(&mut self, types: &[Src<ScriptType>]) -> Option<Src<ScriptType>> {
        let mut iter = types.iter();
        if let Some(first) = iter.next() {
            let mut typ = first;
            for t in iter {
                if t.accepts(typ) {
                    typ = t;
                } else if !typ.accepts(t) {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidArgumentType {
                            expected: typ.cloned(),
                            actual: t.cloned(),
                        })
                        .at(t.loc),
                    );
                }
            }
            Some(typ.clone())
        } else {
            None
        }
    }

    // This must recursively traverse patterns like `(a, (b, (c, d))) = foo`
    // For tuple-to-tuple checking, like function calls, this recursion happens in
    // ScriptType::accepts
    pub(crate) fn validate_assignment(
        &mut self,
        lhs: &Src<Assignee>,
        other: &ScriptType,
        scope: &mut Scope,
    ) {
        match (&lhs.name, &lhs.pattern) {
            (None, None) => {}
            (Some(name), None) => scope.set_local(name.as_ref(), other.clone(), name.loc),
            (_, Some(pattern)) => match other {
                ScriptType::Tuple(tuple) => {
                    self.validate_destruction(pattern, lhs.loc, tuple, scope)
                }
                ScriptType::RecInstance(rec) => {
                    self.validate_destruction(pattern, lhs.loc, &rec.params, scope)
                }
                _ => {
                    self.emit_err(
                        TypeError::new(TypeErrorKind::InvalidDestructure(other.clone()))
                            .at(lhs.loc),
                    );
                }
            },
        }
    }

    fn validate_destruction(
        &mut self,
        lhs: &[Src<Assignee>],
        loc: Loc,
        other: &TupleType,
        scope: &mut Scope,
    ) {
        let mut args = other.iter_args();

        for assignee in lhs {
            let opt_item = args.resolve(assignee.name.as_ref().map(Src::as_ref));

            // XXX Should assign all to Unknown on errors!

            if let Some(item) = &opt_item {
                self.validate_assignment(assignee, item, scope);
            } else {
                self.emit_err(
                    TypeError::new(TypeErrorKind::MissingDestructureArgument {
                        name: assignee.name.as_ref().map(Src::cloned),
                        actual: other.clone(),
                    })
                    .at(assignee.loc),
                );
            }
        }

        if args.next_positional().is_some() {
            self.emit_err(
                TypeError::new(TypeErrorKind::UnexpectedDestructureArgument {
                    actual: other.clone(),
                })
                .at(loc),
            );
        }
    }

    fn eval_tuple_match_pattern(
        &mut self,
        tuple_type: &TupleType,
        patterns: &[MatchPatternItem],
        scope: &mut Scope,
    ) -> TypeResult<()> {
        let resolved = resolve_tuple_patterns(tuple_type, patterns)?;

        for (pattern, item) in resolved.iter().zip(tuple_type.items()) {
            self.eval_match_pattern(pattern, &item.value, scope)?;
        }

        Ok(())
    }

    pub(crate) fn eval_condition_expr(
        &mut self,
        cond: &Src<Expression>,
        scope: &Scope,
    ) -> TypeResult<Scope> {
        let mut inner_scope = scope.clone();

        // Handle Matches variant specifically here, because validate_expr doesn't have any
        // way of affecting the scope.
        if let Expression::Matches(lhs, pattern) = cond.as_ref() {
            let expr_type = self.eval_expr(lhs, scope)?;
            self.eval_match_pattern(pattern, &expr_type, &mut inner_scope)?;
        } else {
            let typ = self.validate_expr(cond, scope)?;
            if !ScriptType::Bool.accepts(&typ) {
                self.emit_err(
                    TypeError::new(TypeErrorKind::InvalidArgumentType {
                        expected: ScriptType::Bool,
                        actual: typ.clone(),
                    })
                    .at(cond.loc),
                );
            }
        }

        Ok(inner_scope)
    }

    fn eval_conditional_body(
        &mut self,
        body: &[Statement],
        else_body: &Option<Vec<Statement>>,
        body_scope: Scope,
        else_scope: Scope,
    ) -> TypeResult<Option<ReturnType>> {
        let body_ret = self.validate_block(body, body_scope);

        let else_ret = else_body
            .as_ref()
            .and_then(|else_body| self.validate_block(else_body, else_scope));

        let return_type = match (body_ret, else_ret) {
            (Some(l), Some(r)) if l.is_explicit && r.is_explicit => {
                let types = vec![l.typ.clone(), r.typ.clone()];
                let typ = self
                    .most_specific_type(&types)
                    .unwrap_or(Src::new(ScriptType::identity(), Loc::void()));
                Some(ReturnType::explicit(typ))
            }
            (Some(typ), None) | (None, Some(typ)) if typ.is_explicit => Some(typ.into_opt()),
            _ => None,
        };

        Ok(return_type)
    }

    fn eval_match_arm(
        &mut self,
        arm: &MatchArm,
        expr_type: &ScriptType,
        scope: &Scope,
    ) -> TypeResult<Src<ScriptType>> {
        let mut inner_scope = scope.clone();
        self.eval_match_pattern(&arm.pattern, expr_type, &mut inner_scope)?;
        self.eval_expr(&arm.expr, &inner_scope)
    }

    pub(crate) fn eval_match_pattern(
        &mut self,
        pattern: &Src<MatchPattern>,
        expr_type: &ScriptType,
        scope: &mut Scope,
    ) -> TypeResult<()> {
        match pattern.as_ref() {
            MatchPattern::Assignee(name) => {
                scope.set_local(name, expr_type.flatten().clone(), pattern.loc);
            }
            MatchPattern::FallibleOk(ok_pattern) => {
                let (ok_type, _) = expr_type.as_fallible()?;
                self.eval_match_pattern(ok_pattern, ok_type, scope)?;
            }
            MatchPattern::FallibleErr(err_pattern) => {
                let (_, err_type) = expr_type.as_fallible()?;
                self.eval_match_pattern(err_pattern, err_type, scope)?;
            }
            MatchPattern::Tuple(args_pattern) => {
                if let Some(tuple) = expr_type.flatten().as_tuple() {
                    self.eval_tuple_match_pattern(tuple, args_pattern, scope)?
                } else {
                    self.emit_err(
                        TypeError::invalid_pattern(expr_type.clone(), pattern).at(pattern.loc),
                    );
                }
            }
            MatchPattern::Variant(_, name, Some(args_pattern)) => {
                if let ScriptType::UnionInstance(e) = expr_type.flatten() {
                    let (_, var_typ) = e.find_variant(name).ok_or_else(|| {
                        TypeError::new(TypeErrorKind::UndefinedVariant {
                            type_name: e.name.cloned(),
                            variant_name: name.cloned(),
                        })
                        .at(pattern.loc)
                    })?;

                    if let Some(params) = &var_typ.params {
                        self.eval_tuple_match_pattern(params, args_pattern, scope)?
                    }
                } else {
                    self.emit_err(
                        TypeError::invalid_pattern(expr_type.clone(), pattern).at(pattern.loc),
                    );
                };
            }
            _ => (),
        }

        Ok(())
    }

    fn emit_err(&mut self, err: TypeError) {
        self.errors.push(err);
    }

    fn collect_errors(&mut self, tv: TypeValidator) {
        self.errors.extend(tv.errors);
    }
}

fn infer_types(formal: &ScriptType, actual: &ScriptType) -> TypeResult<HashMap<u16, ScriptType>> {
    let mut found = HashMap::new();

    match (formal, actual) {
        (ScriptType::Infer(n), _) => {
            found.insert(*n, actual.clone());
        }
        (ScriptType::List(formal), ScriptType::List(inner)) => {
            found.extend(infer_types(formal, inner)?);
        }
        (ScriptType::List(formal), ScriptType::Range) => {
            found.extend(infer_types(formal, &ScriptType::Int)?);
        }
        (ScriptType::Function(formal), ScriptType::Function(actual)) => {
            found.extend(infer_tuple_types(&formal.params, &actual.params)?);
            found.extend(infer_types(&formal.ret, &actual.ret)?);
        }
        (ScriptType::Function(formal), ScriptType::ScriptFunction(actual)) => {
            found.extend(infer_tuple_types(&formal.params, &actual.function.params)?);
            found.extend(infer_types(&formal.ret, &actual.function.ret)?);
        }
        (ScriptType::Function(formal), ScriptType::NativeFunction(fun)) => {
            let arguments = TupleType::identity(); // How to get actual args here?
            found.extend(infer_types(&formal.ret, &fun.return_type(&arguments)?)?);
        }
        (ScriptType::Function(formal), ScriptType::NativeTypeMethodBound(met, typedef)) => {
            let arguments = TupleType::identity(); // How to get actual args here?
            found.extend(infer_types(
                &formal.ret,
                &met.return_type(typedef, &arguments)?,
            )?);
        }
        (ScriptType::Function(formal), ScriptType::UnionVariant { def, .. }) => {
            found.extend(infer_types(
                &formal.ret,
                &ScriptType::UnionInstance(Arc::clone(def)),
            )?);
        }
        (ScriptType::Tuple(formal), ScriptType::Tuple(actual)) => {
            found.extend(infer_tuple_types(formal, actual)?);
        }
        _ => (),
    }

    Ok(found)
}

fn infer_tuple_types(
    formal: &TupleType,
    actual: &TupleType,
) -> TypeResult<HashMap<u16, ScriptType>> {
    let mut found = HashMap::new();
    for (f, g) in formal.items().iter().zip(actual.items()) {
        found.extend(infer_types(&f.value, &g.value)?);
    }
    Ok(found)
}

fn apply_inferred_types(
    t: &ScriptType,
    found_types: &HashMap<u16, ScriptType>,
) -> TypeResult<(ScriptType, bool)> {
    let ret = match t {
        ScriptType::Infer(n) => {
            if let Some(ret) = found_types.get(n) {
                (ret.clone(), true)
            } else {
                (t.clone(), false)
            }
        }
        ScriptType::Opt(inner) => {
            let (inner, complete) = apply_inferred_types(inner, found_types)?;
            (ScriptType::opt_of(inner), complete)
        }
        ScriptType::Fallible(inner_value, inner_error) => {
            let (inner_value, value_complete) = apply_inferred_types(inner_value, found_types)?;
            let (inner_error, error_complete) = apply_inferred_types(inner_error, found_types)?;
            (
                ScriptType::fallible_of(inner_value, inner_error),
                value_complete && error_complete,
            )
        }
        ScriptType::Tuple(tuple) => {
            let (tuple, complete) = apply_inferred_types_tuple(tuple, found_types)?;
            (ScriptType::Tuple(tuple), complete)
        }
        ScriptType::List(inner) => {
            let (inner, complete) = apply_inferred_types(inner, found_types)?;
            (ScriptType::list_of(inner), complete)
        }
        ScriptType::Function(fun) => {
            let (params, params_complete) = apply_inferred_types_tuple(&fun.params, found_types)?;
            let (ret, ret_complete) = apply_inferred_types(&fun.ret, found_types)?;
            (
                ScriptType::Function(FunctionType::new(params, ret)),
                params_complete && ret_complete,
            )
        }
        ScriptType::NativeFunction(f) => {
            // XXX Assuming no arguments here might be an issue
            let args = f.arguments_type(&TupleType::identity())?;
            let (params, params_complete) = apply_inferred_types_tuple(&args, found_types)?;
            let (ret, ret_complete) = apply_inferred_types(&f.return_type(&params)?, found_types)?;
            (
                ScriptType::Function(FunctionType::new(params, ret)),
                params_complete && ret_complete,
            )
        }
        ScriptType::NativeMethodBound(met, subj) => {
            let (params, params_complete) =
                apply_inferred_types_tuple(&met.arguments_type(subj)?, found_types)?;
            let (ret, ret_complete) =
                apply_inferred_types(&met.return_type(subj, &params)?, found_types)?;
            (
                ScriptType::Function(FunctionType::new(params, ret)),
                params_complete && ret_complete,
            )
        }
        ScriptType::NativeTypeMethodBound(met, typedef) => {
            let (params, params_complete) =
                apply_inferred_types_tuple(&met.arguments_type(typedef)?, found_types)?;
            let (ret, ret_complete) =
                apply_inferred_types(&met.return_type(typedef, &params)?, found_types)?;
            (
                ScriptType::Function(FunctionType::new(params, ret)),
                params_complete && ret_complete,
            )
        }
        other => (other.clone(), true),
    };

    Ok(ret)
}

fn apply_inferred_types_tuple(
    tuple: &TupleType,
    found_types: &HashMap<u16, ScriptType>,
) -> TypeResult<(TupleType, bool)> {
    let items: Vec<_> = tuple
        .items()
        .iter()
        .map(|it| {
            let (inferred, complete) = apply_inferred_types(&it.value, found_types)?;
            Ok((TupleItemType::new(it.name.clone(), inferred), complete))
        })
        .collect::<TypeResult<Vec<_>>>()?;

    let all_complete = items.iter().all(|(_, complete)| *complete);
    let items = items.into_iter().map(|(t, _)| t).collect();

    Ok((TupleType::new(items), all_complete))
}
