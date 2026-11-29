use std::sync::Arc;

use crate::{
    ident::Ident,
    lexer::{Loc, Src},
    parser::{
        Assignee, CallExpression, Expression, MatchPattern, MatchPatternItem, Statement,
        TypeExpression,
    },
    pattern_matching::PatternValidator,
    runtime::Runtime,
    script_type::{ScriptType, TupleType},
    type_scope::TypeDefinition,
    validate::{Scope, Validator},
};

#[derive(Debug, Clone)]
pub struct Reference {
    pub name: Ident,
    pub script_type: ScriptType,
    pub ref_loc: Loc,
    pub def_loc: Loc,
}

pub(crate) struct Inspector {
    validator: Validator,
    offset: usize,
}

impl Inspector {
    pub(crate) fn new(runtime: Runtime, offset: usize) -> Self {
        let validator = Validator::new(runtime);
        Self { validator, offset }
    }

    pub(crate) fn inspect(&mut self, ast: &[Statement]) -> Option<Reference> {
        self.inspect_block(ast, self.validator.global_scope())
    }

    fn inspect_block(&mut self, ast: &[Statement], mut scope: Scope) -> Option<Reference> {
        for node in ast {
            // Recursively check if our current position (offset) is inside this statement
            if let Some(found) = self.inspect_statement(node, &scope) {
                return Some(found);
            }

            // If not, then use the validator to evaluate the statement, updating the scope for
            // subsequent statements
            let _ = self.validator.eval_single_statement(node, &mut scope);
        }

        None
    }

    fn inspect_statement(&mut self, node: &Statement, scope: &Scope) -> Option<Reference> {
        // XXX Can be more effective if Statement is Src, but probably
        // not reduce code complexity.

        match node {
            Statement::Expression(expr) => self.inspect_expr(expr, scope),
            Statement::Assignment { assignee, value } => {
                self.inspect_expr(value, scope).or_else(|| {
                    let expr_type = self
                        .validator
                        .eval_expr(value, scope)
                        .map(Src::into_inner)
                        .unwrap_or(ScriptType::Unknown);

                    self.inspect_assignment(assignee, &expr_type)
                })
            }
            Statement::Return(expr) => expr
                .as_ref()
                .and_then(|expr| self.inspect_expr(expr, scope)),
            Statement::IfIn {
                assignee,
                value,
                body,
                else_body,
            } => {
                if let Some(reference) = self.inspect_expr(value, scope) {
                    return Some(reference);
                }

                let typ = self
                    .validator
                    .eval_expr(value, scope)
                    .map(|t| t.flatten().clone())
                    .unwrap_or(ScriptType::Unknown);
                let mut inner_scope = scope.clone();
                self.validator
                    .validate_assignment(assignee, &typ, &mut inner_scope);

                self.inspect_block(body, inner_scope).or_else(|| {
                    else_body
                        .as_ref()
                        .and_then(|body| self.inspect_block(body, scope.clone()))
                })
            }
            Statement::Condition {
                cond,
                body,
                else_body,
            } => {
                if let Some(reference) = self.inspect_expr(cond, scope) {
                    return Some(reference);
                }

                let inner_scope = self
                    .validator
                    .eval_condition_expr(cond, scope)
                    .unwrap_or_else(|_| scope.clone());

                self.inspect_block(body, inner_scope).or_else(|| {
                    else_body
                        .as_ref()
                        .and_then(|body| self.inspect_block(body, scope.clone()))
                })
            }
            Statement::Iteration {
                assignee,
                iterable,
                body,
            } => {
                if let Some(reference) = self.inspect_expr(iterable, scope) {
                    return Some(reference);
                }

                let inner_scope = self
                    .validator
                    .eval_iteration_expr(assignee, iterable, scope);

                self.inspect_block(body, inner_scope)
            }
            Statement::FunctionDefinition { prefix, name, fun } => {
                if let Some(prefix) = prefix
                    && self.is_inside(prefix.loc)
                {
                    return self.inspect_typename(prefix, scope);
                }

                if self.is_inside(name.loc) {
                    // Return type of function
                    return None;
                }

                // Parameters...
                if self.is_inside(fun.params.loc) {
                    for param in fun.params.as_ref() {
                        if param.name.as_ref().is_some_and(|n| self.is_inside(n.loc))
                            || self.is_inside(param.type_expr.loc)
                        {
                            // XXX Create something like inspect_type_expr...
                            return match param.type_expr.as_ref() {
                                TypeExpression::TypeName(name) => {
                                    self.inspect_typename(name, scope)
                                }
                                _ => None,
                            };
                        }
                    }

                    return None;
                }

                let mut inner_scope = scope.capture();

                // Add arguments to scope
                if let Ok(fun) = self.validator.eval_function_signature(fun, &scope.types) {
                    for par in fun.params.items() {
                        if let Some(name) = &par.name {
                            inner_scope.set_local(name.cloned(), par.value.clone(), name.loc);
                        }
                    }
                } else {
                    for par in fun.params.as_ref() {
                        if let Some(name) = &par.name {
                            inner_scope.set_local(name.cloned(), ScriptType::Unknown, name.loc);
                        }
                    }
                }

                // XXX By inspecting the block immediately here, we don't support functions defined
                // below in the script. We would need the same type of trickery here that we have
                // inside validator. Since we're using validator, we are already doing a lot of the
                // plumbing. Maybe we simply need to traverse into the function body when called...
                self.inspect_block(&fun.body, inner_scope)
            }
            _ => None,
        }
    }

    fn inspect_expr(&mut self, expr: &Src<Expression>, scope: &Scope) -> Option<Reference> {
        use Expression::*;

        if self.is_inside(expr.loc) {
            match expr.as_ref() {
                Ref(ident) => scope
                    .lookup_local(ident)
                    .map(|src| Reference {
                        name: Ident::clone(ident),
                        script_type: src.cloned(),
                        ref_loc: ident.loc,
                        def_loc: src.loc,
                    })
                    .or_else(|| self.inspect_typename(ident, scope)),

                PrefixedName(prefix, name) => {
                    if let Some(typedef) = scope.types.get(prefix) {
                        match typedef {
                            TypeDefinition::RecDefinition(def) => todo!(),
                            TypeDefinition::UnionDefinition(def) => {
                                if self.is_inside(prefix.loc) {
                                    Some(Reference {
                                        name: def.name.cloned(),
                                        script_type: ScriptType::UnionInstance(Arc::clone(def)),
                                        ref_loc: prefix.loc,
                                        def_loc: def.name.loc,
                                    })
                                } else {
                                    def.find_variant(name).map(|(_, var)| Reference {
                                        name: name.cloned(),
                                        script_type: ScriptType::UnionInstance(Arc::clone(def)),
                                        ref_loc: name.loc,
                                        def_loc: var.name.loc,
                                    })

                                    // else: methods
                                }
                            }
                            TypeDefinition::EnumDefinition(def) => {
                                if self.is_inside(prefix.loc) {
                                    Some(Reference {
                                        name: def.name.cloned(),
                                        script_type: ScriptType::EnumInstance(Arc::clone(def)),
                                        ref_loc: prefix.loc,
                                        def_loc: def.name.loc,
                                    })
                                } else {
                                    def.find_value(name).map(|val| Reference {
                                        name: val.name.cloned(),
                                        // FIXME Should use/include the underlaying type
                                        script_type: ScriptType::EnumInstance(Arc::clone(def)),
                                        ref_loc: name.loc,
                                        def_loc: val.name.loc,
                                    })

                                    // else: methods
                                }
                            }
                            TypeDefinition::NativeType(_) => None,
                        }
                    } else {
                        None
                    }
                }

                Access { subject, key } => {
                    if let Some(reference) = self.inspect_expr(subject, scope) {
                        return Some(reference);
                    }

                    let subject = self
                        .validator
                        .eval_expr(subject, scope)
                        .map(Src::into_inner)
                        .unwrap_or(ScriptType::Unknown);

                    match subject {
                        ScriptType::RecInstance(rec) => {
                            return rec.params.lookup_named(key.as_ref()).map(|attr| Reference {
                                name: Ident::qualified_name(&rec.name, key.as_ref()),
                                script_type: attr.cloned(),
                                ref_loc: key.loc,
                                def_loc: attr.loc,
                            });
                            // Else methods...
                        }
                        ScriptType::Tuple(tuple) => {
                            return tuple.lookup_named(key.as_ref()).map(|attr| Reference {
                                name: key.cloned(),
                                script_type: attr.cloned(),
                                ref_loc: key.loc,
                                def_loc: attr.loc,
                            });
                        }
                        _ => (),
                    }

                    // if let Some(method) = self.runtime.lookup_type_method(&subject, key) {
                    //     todo!()
                    // }

                    None
                }

                Literal(_) => None,
                Arguments => None,

                String(parts) => parts.iter().find_map(|expr| self.inspect_expr(expr, scope)),

                List(l) => l.iter().find_map(|item| self.inspect_expr(item, scope)),

                Tuple(t) => {
                    if self.is_inside(t.loc) {
                        t.as_ref()
                            .iter()
                            .find_map(|arg| self.inspect_expr(&arg.expr, scope))
                    } else {
                        None
                    }
                }

                LogicNot(expr) | Negate(expr) | Try(expr) | Unwrap(expr) => {
                    self.inspect_expr(expr, scope)
                }

                LogicAnd(lhs, rhs)
                | LogicOr(lhs, rhs)
                | Equal(lhs, rhs)
                | NotEqual(lhs, rhs)
                | LessThan(lhs, rhs)
                | GreaterThan(lhs, rhs)
                | LessOrEqual(lhs, rhs)
                | GreaterOrEqual(lhs, rhs)
                | Subtraction(lhs, rhs)
                | Addition(lhs, rhs)
                | Multiplication(lhs, rhs)
                | Division(lhs, rhs)
                | Modulo(lhs, rhs)
                | Range(lhs, rhs)
                | Coalesce(lhs, rhs)
                | Pipe(lhs, rhs) => self
                    .inspect_expr(lhs, scope)
                    .or_else(|| self.inspect_expr(rhs, scope)),

                Call { subject, arguments } => self
                    .inspect_expr(subject, scope)
                    .or_else(|| self.inspect_arguments(arguments, scope)),

                Matches(expr, _) => self.inspect_expr(expr, scope),
                Match { expr, arms, .. } => self.inspect_expr(expr, scope).or_else(|| {
                    let expr_type = self
                        .validator
                        .eval_expr(expr, scope)
                        .map(Src::into_inner)
                        .unwrap_or(ScriptType::Unknown);

                    arms.iter().find_map(|arm| {
                        self.inspect_match_pattern(&arm.pattern, &expr_type)
                            .or_else(|| {
                                let mut inner = scope.clone();
                                let _ = self.validator.eval_match_pattern(
                                    &arm.pattern,
                                    &expr_type,
                                    &mut inner,
                                );
                                self.inspect_expr(&arm.expr, &inner)
                            })
                    })
                }),

                Function(fun) => todo!(),
            }
        } else {
            None
        }
    }

    fn inspect_arguments(&mut self, args: &CallExpression, scope: &Scope) -> Option<Reference> {
        match args {
            CallExpression::Inline(inline) => {
                if self.is_inside(inline.loc) {
                    inline.as_ref().iter().find_map(|arg|
                        // XXX Check arg.name -> Go to function definition
                        self.inspect_expr(&arg.expr, scope))
                } else {
                    None
                }
            }
            CallExpression::Destructure(src) => {
                if self.is_inside(src.loc) {
                    self.inspect_expr(src, scope)
                } else {
                    None
                }
            }
            CallExpression::DestructureImplicit(loc) => {
                if self.is_inside(*loc) {
                    todo!("return ref to 'arguments' in scope")
                } else {
                    None
                }
            }
        }
    }

    fn inspect_assignment(&self, lhs: &Src<Assignee>, expr_type: &ScriptType) -> Option<Reference> {
        if self.is_inside(lhs.loc) {
            match (&lhs.name, &lhs.pattern) {
                (None, None) => None,
                (Some(name), None) => Some(Reference {
                    name: name.cloned(),
                    script_type: expr_type.clone(),
                    ref_loc: lhs.loc,
                    def_loc: name.loc,
                }),
                (_, Some(pattern)) => match expr_type {
                    ScriptType::Tuple(tuple) => self.inspect_destruction(pattern, tuple),
                    _ => None,
                },
            }
        } else {
            None
        }
    }

    fn inspect_destruction(
        &self,
        pattern: &[Src<Assignee>],
        tuple: &TupleType,
    ) -> Option<Reference> {
        let mut args = tuple.iter_args();

        for assignee in pattern {
            let opt_item = args.resolve(assignee.name.as_ref().map(Src::as_ref));

            if self.is_inside(assignee.loc) {
                return opt_item
                    .as_ref()
                    .and_then(|item| self.inspect_assignment(assignee, item));
            }
        }

        None
    }

    fn inspect_match_pattern(
        &mut self,
        pattern: &Src<MatchPattern>,
        expr_type: &ScriptType,
    ) -> Option<Reference> {
        match pattern.as_ref() {
            MatchPattern::Discard => None,
            MatchPattern::Literal(_) => None,

            MatchPattern::Assignee(a) => Some(Reference {
                name: a.clone(),
                script_type: expr_type.flatten().clone(),
                ref_loc: pattern.loc,
                def_loc: pattern.loc,
            }),

            MatchPattern::FallibleOk(pattern) => expr_type
                .as_fallible()
                .ok()
                .and_then(|(ok, _)| self.inspect_match_pattern(pattern, ok)),

            MatchPattern::FallibleErr(_) => expr_type
                .as_fallible()
                .ok()
                .and_then(|(_, err)| self.inspect_match_pattern(pattern, err)),

            MatchPattern::Tuple(args_pattern) => expr_type
                .flatten()
                .as_tuple()
                .and_then(|tuple| self.inspect_tuple_match_pattern(tuple, args_pattern)),

            MatchPattern::Variant(prefix, name, args_pattern) => {
                if let ScriptType::UnionInstance(def) = expr_type.flatten() {
                    def.find_variant(name).and_then(|(_, var)| {
                        if self.is_inside(name.loc) {
                            Some(Reference {
                                name: Ident::clone(&var.name),
                                script_type: ScriptType::UnionInstance(Arc::clone(def)),
                                ref_loc: name.loc,
                                def_loc: var.name.loc,
                            })
                        } else {
                            args_pattern.as_ref().and_then(|patterns| {
                                var.params.as_ref().and_then(|params| {
                                    self.inspect_tuple_match_pattern(params, patterns)
                                })
                            })
                        }
                    })
                } else {
                    None
                }
            }
        }
    }

    fn inspect_tuple_match_pattern(
        &mut self,
        tuple_type: &TupleType,
        patterns: &[MatchPatternItem],
    ) -> Option<Reference> {
        let resolved = self
            .validator
            .pattern_validator()
            .resolve_tuple_patterns(tuple_type, patterns);

        for (pattern, item) in resolved.iter().zip(tuple_type.items()) {
            if self.is_inside(pattern.loc) {
                return self.inspect_match_pattern(pattern, &item.value);
            }
        }

        None
    }

    fn inspect_typename(&self, name: &Src<Ident>, scope: &Scope) -> Option<Reference> {
        scope.types.get(name).and_then(|typedef| match typedef {
            TypeDefinition::RecDefinition(def) => Some(Reference {
                name: Ident::clone(&def.name),
                script_type: ScriptType::RecInstance(Arc::clone(def)),
                ref_loc: name.loc,
                def_loc: def.name.loc,
            }),
            TypeDefinition::UnionDefinition(def) => Some(Reference {
                name: Ident::clone(&def.name),
                script_type: ScriptType::UnionInstance(Arc::clone(def)),
                ref_loc: name.loc,
                def_loc: def.name.loc,
            }),
            TypeDefinition::EnumDefinition(def) => Some(Reference {
                name: Ident::clone(&def.name),
                script_type: ScriptType::EnumInstance(Arc::clone(def)),
                ref_loc: name.loc,
                def_loc: def.name.loc,
            }),
            TypeDefinition::NativeType(_) => None,
        })
    }

    fn is_inside(&self, loc: Loc) -> bool {
        loc.contains(self.offset)
    }
}
