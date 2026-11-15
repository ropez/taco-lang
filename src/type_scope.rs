use std::{collections::HashMap, fmt::Write, sync::Arc};

use crate::{
    error::{TypeError, TypeErrorKind, TypeResult},
    ident::Ident,
    lexer::{Loc, Src},
    native::NativeTypeRef,
    parser::{
        AttributeExpression, EnumExpression, Expression, Function, Literal, ParamExpression,
        Record, TypeExpression, UnionExpression,
    },
    script_type::{
        EnumType, EnumValue, FunctionType, RecType, ScriptType, TupleItemType, TupleType,
        TypeAttribute, UnionType, UnionVariantType,
    },
    script_value::{ScriptValue, Tuple, TupleItem},
};

#[derive(Debug, Clone)]
pub enum TypeDefinition {
    RecDefinition(Arc<RecType>),
    UnionDefinition(Arc<UnionType>),
    EnumDefinition(Arc<EnumType>),
    NativeType(NativeTypeRef),
}

#[derive(Clone)]
pub struct TypeScope {
    types: HashMap<Ident, TypeDefinition>,
    expected_type: Option<ScriptType>,
    self_type: Option<ScriptType>,
}

impl TypeScope {
    pub fn new(types: HashMap<Ident, TypeDefinition>) -> Self {
        Self {
            types,
            expected_type: None,
            self_type: None,
        }
    }

    pub(crate) fn with_expected(&self, exp: impl Into<Option<ScriptType>>) -> Self {
        Self {
            types: self.types.clone(),
            expected_type: exp.into(),
            self_type: self.self_type.clone(),
        }
    }

    pub(crate) fn with_self_type(&self, self_type: impl Into<ScriptType>) -> Self {
        Self {
            types: self.types.clone(),
            expected_type: self.expected_type.clone(),
            self_type: Some(self_type.into()),
        }
    }

    pub(crate) fn resolve_self_type(
        &self,
        self_type_prefix: &Option<Src<Ident>>,
    ) -> TypeResult<Self> {
        if let Some(prefix) = &self_type_prefix {
            if let Some(typedef) = self.get(prefix) {
                let self_type = ScriptType::from(typedef);
                Ok(self.with_self_type(self_type))
            } else {
                Err(TypeError::new(TypeErrorKind::TypeNotFound(prefix.cloned())).at(prefix.loc))
            }
        } else {
            Ok(self.clone())
        }
    }

    pub(crate) fn get(&self, name: &Ident) -> Option<&TypeDefinition> {
        self.types.get(name)
    }

    pub(crate) fn insert(&mut self, name: impl Into<Ident>, def: TypeDefinition) {
        self.types.insert(name.into(), def);
    }
}

pub(crate) fn eval_function(source: &Function, scope: &TypeScope) -> TypeResult<Arc<FunctionType>> {
    let mut tv = TypeValidator::new();
    let params = tv.eval_params(&source.params, scope);
    let ret = source
        .type_expr
        .as_ref()
        .map(|expr| tv.eval_type_expr(expr, scope))
        .unwrap_or_else(ScriptType::identity);

    let function = FunctionType::new(params, ret);

    Ok(function)
}

pub(crate) struct TypeValidator {
    pub(crate) errors: Vec<TypeError>,
}

impl TypeValidator {
    pub(crate) fn new() -> Self {
        Self { errors: Vec::new() }
    }

    pub(crate) fn eval_rec(&mut self, rec: &Record, scope: &TypeScope) -> TypeDefinition {
        let rec_type = RecType::new_with_attrs(
            rec.name.clone(),
            self.eval_params(&rec.params, scope),
            self.eval_type_attrs(&rec.attrs),
        );

        TypeDefinition::RecDefinition(rec_type)
    }

    pub(crate) fn eval_union(
        &mut self,
        def: &UnionExpression,
        scope: &TypeScope,
    ) -> TypeDefinition {
        let union_type = UnionType::new_with_attrs(
            def.name.clone(),
            def.variants
                .iter()
                .map(|v| {
                    let params = v.params.as_ref().map(|p| self.eval_params(p, scope));

                    UnionVariantType::new_with_attrs(
                        v.name.clone(),
                        params,
                        self.eval_type_attrs(&v.attrs),
                    )
                })
                .collect::<Vec<UnionVariantType>>(),
            self.eval_type_attrs(&def.attrs),
        );

        TypeDefinition::UnionDefinition(union_type)
    }

    pub(crate) fn eval_enum(&mut self, def: &EnumExpression, scope: &TypeScope) -> TypeDefinition {
        let values: Vec<_> = def
            .values
            .iter()
            .map(|v| EnumValue {
                name: v.name.clone(),
                value: self.try_static_eval(&v.expr),
            })
            .collect();
        let enum_type =
            EnumType::new_with_attrs(def.name.clone(), values, self.eval_type_attrs(&def.attrs));
        TypeDefinition::EnumDefinition(enum_type)
    }

    pub(crate) fn eval_params(
        &mut self,
        params: &[ParamExpression],
        scope: &TypeScope,
    ) -> TupleType {
        let mut items = Vec::new();

        let expected_params = if let Some(ScriptType::Function(fun)) = &scope.expected_type {
            Some(fun.params.items())
        } else {
            None
        };

        if let Some(expected) = expected_params {
            let mut expected_positional = expected.iter().filter(|arg| arg.name.is_none());
            for param in params {
                let exp = if let Some(name) = &param.name {
                    expected
                        .iter()
                        .find(|e| e.name.as_ref().is_some_and(|n| n.as_ref() == name.as_ref()))
                        .or_else(|| expected_positional.next())
                } else {
                    expected_positional.next()
                };
                let typ = self.eval_type_expr(
                    &param.type_expr,
                    &scope.with_expected(exp.map(|it| it.value.clone())),
                );

                // XXX Should evaluate _type_ of expression, not only value
                // E.g. This should fail validation, but fails in runtime:
                // @json(name: 2)

                let attrs = self.eval_type_attrs(&param.attrs);

                items.push(TupleItemType::new_with_attrs(
                    param.name.clone(),
                    typ,
                    attrs,
                ))
            }
        } else {
            for param in params {
                let typ = self.eval_type_expr(&param.type_expr, scope);
                let attrs = self.eval_type_attrs(&param.attrs);

                items.push(TupleItemType::new_with_attrs(
                    param.name.clone(),
                    typ,
                    attrs,
                ))
            }
        }

        TupleType::new(items)
    }

    pub(crate) fn eval_type_expr(
        &mut self,
        type_expr: &Src<TypeExpression>,
        scope: &TypeScope,
    ) -> ScriptType {
        match type_expr.as_ref() {
            TypeExpression::Int => ScriptType::Int,
            TypeExpression::Char => ScriptType::Char,
            TypeExpression::Str => ScriptType::Str,
            TypeExpression::Bool => ScriptType::Bool,
            TypeExpression::Range => ScriptType::Range,
            TypeExpression::Tuple(params) => {
                let types = self.eval_params(params, scope);
                ScriptType::Tuple(types)
            }
            TypeExpression::List(inner) => {
                let inner = self.eval_type_expr(inner.as_ref(), scope);
                ScriptType::list_of(inner)
            }
            TypeExpression::Opt(inner) => {
                let inner = self.eval_type_expr(inner.as_ref(), scope);
                ScriptType::opt_of(inner)
            }
            TypeExpression::Fallible(val, err) => {
                let inner_value = self.eval_type_expr(val.as_ref(), scope);
                let inner_error = self.eval_type_expr(err.as_ref(), scope);
                ScriptType::fallible_of(inner_value, inner_error)
            }
            TypeExpression::TypeName(ident) => match scope.get(ident) {
                Some(typedef) => ScriptType::from(typedef),
                None => {
                    self.errors.push(
                        TypeError::new(TypeErrorKind::UndefinedReference(ident.cloned()))
                            .at(type_expr.loc),
                    );
                    ScriptType::Unknown
                }
            },
            TypeExpression::SelfType => {
                if let Some(t) = &scope.self_type {
                    t.clone()
                } else {
                    self.errors
                        .push(TypeError::new(TypeErrorKind::SelfNotAllowed).at(type_expr.loc));
                    ScriptType::Unknown
                }
            }
            TypeExpression::Infer => {
                if let Some(t) = &scope.expected_type {
                    t.clone()
                } else {
                    self.errors
                        .push(TypeError::new(TypeErrorKind::TypeNotInferred).at(type_expr.loc));
                    ScriptType::Unknown
                }
            }
        }
    }

    fn eval_type_attrs(&mut self, attrs: &[Src<AttributeExpression>]) -> Vec<TypeAttribute> {
        attrs
            .iter()
            .map(|expr| {
                let args = expr.args.as_ref().map(|args| {
                    let items = args
                        .as_ref()
                        .iter()
                        .map(|a| TupleItem::new(a.name.clone(), self.try_static_eval(&a.expr)))
                        .collect();
                    Tuple::new(items)
                });

                TypeAttribute {
                    name: expr.name.cloned(),
                    args,
                }
            })
            .collect()
    }

    fn try_static_eval(&mut self, expr: &Src<Expression>) -> ScriptValue {
        match expr.as_ref() {
            Expression::Literal(literal) => match literal {
                Literal::Str(s) => ScriptValue::string(Arc::clone(s)),
                Literal::True => ScriptValue::Boolean(true),
                Literal::False => ScriptValue::Boolean(false),
                Literal::Int(n) => ScriptValue::Int(*n),
                Literal::Char(c) => ScriptValue::Char(*c),
            },
            Expression::String(parts) => {
                let mut builder = String::new();
                for expr in parts {
                    let val = self.try_static_eval(expr);
                    write!(builder, "{}", val).unwrap();
                }
                ScriptValue::string(builder)
            }
            Expression::Addition(lhs, rhs) => {
                self.try_static_arithmetic(i64::checked_add, lhs, rhs, expr.loc)
            }
            Expression::Subtraction(lhs, rhs) => {
                self.try_static_arithmetic(i64::checked_sub, lhs, rhs, expr.loc)
            }
            _ => {
                self.errors
                    .push(TypeError::new(TypeErrorKind::InvalidStaticExpression).at(expr.loc));
                ScriptValue::opt(None)
            }
        }
    }

    fn try_static_arithmetic<F>(
        &mut self,
        op: F,
        lhs: &Src<Expression>,
        rhs: &Src<Expression>,
        loc: Loc,
    ) -> ScriptValue
    where
        F: FnOnce(i64, i64) -> Option<i64>,
    {
        let lhs = self.try_static_eval(lhs);
        let rhs = self.try_static_eval(rhs);

        if let (ScriptValue::Int(lhs), ScriptValue::Int(rhs)) = (lhs, rhs) {
            op(lhs, rhs)
                .map(ScriptValue::Int)
                .unwrap_or(ScriptValue::NaN)
        } else {
            self.errors
                .push(TypeError::new(TypeErrorKind::InvalidStaticExpression).at(loc));
            ScriptValue::NaN
        }
    }
}
