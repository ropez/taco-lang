use std::{fmt, slice, sync::Arc};

use crate::{
    error::{TypeError, TypeErrorKind, TypeResult},
    fmt::fmt_tuple,
    ident::Ident,
    lexer::{Loc, Src},
    native::{NativeFunctionRef, NativeMethodRef, NativeType, NativeTypeMethodRef, NativeTypeRef},
    parser::Function,
    script_value::{ScriptValue, Tuple},
    type_scope::TypeDefinition,
    validate::Scope,
};

#[derive(Debug, Clone)]
pub enum ScriptType {
    Bool,
    Int,
    Char,
    Range,
    Str,
    Opt(Box<ScriptType>),
    Fallible(Box<ScriptType>, Box<ScriptType>),
    List(Box<ScriptType>),
    Tuple(TupleType),
    RecInstance(Arc<RecType>),

    UnionInstance(Arc<UnionType>),
    EnumInstance(Arc<EnumType>),

    // Special type used where an optional value is known to be None,
    // and can pass for any Opt type.
    None,

    // Special type used where a list is known to be empty, and can pass
    // for any List type.
    EmptyList,

    // This is the type of the 'factory' function for creating a union instance.
    // Maybe it's not necessary, as we can map the type to Function instead.
    UnionVariant {
        params: TupleType,
        def: Arc<UnionType>,
    },
    Function(Arc<FunctionType>),

    // We don't need to "bind" the type to a script function, to be able to validate calls,
    // we only need to know that it is bound. XXX Or maybe if we bound the type, we could validate
    // that the function is really associated with the correct type, and not just a type with the
    // same name.
    ScriptFunction(ScriptFunction),

    NativeFunction(NativeFunctionRef),

    // We need to bind these to the type during type validation, because they can be called on
    // different types. E.g. .with can be called on any record type.
    NativeMethodBound(NativeMethodRef, Box<ScriptType>),
    NativeTypeMethodBound(NativeTypeMethodRef, TypeDefinition),

    // Special type used to represent an inferred inner type, e.g. state(x: ?): [?] is represented as
    // Function ( params: (Infer(1)), ret: List<Infer(1)> }
    Infer(u16),

    // User internally to represent when a type is not yet known. E.g. an expression that yields an
    // error of type "E" can have a type of Fallible<Unknown, E>. The type must eventually be
    // resolved to a known type, otherwise it's an error.
    Unknown,

    // Return type of a function that returns nothing (like void).
    Never,

    Native(NativeTypeRef),
}

impl ScriptType {
    // Use () to represent nothing, like Rust
    pub const fn identity() -> Self {
        Self::Tuple(TupleType::identity())
    }

    pub fn list_of(inner: ScriptType) -> Self {
        Self::List(inner.into())
    }

    pub fn opt_of(inner: ScriptType) -> ScriptType {
        Self::Opt(inner.into())
    }

    pub fn fallible_of(inner_value: ScriptType, inner_error: ScriptType) -> ScriptType {
        Self::Fallible(inner_value.into(), inner_error.into())
    }

    pub fn accepts(&self, other: &ScriptType) -> bool {
        match (self, other) {
            (ScriptType::Infer(_), _) => true,
            (ScriptType::Unknown, _) => true,
            (ScriptType::Int, ScriptType::Int) => true,
            (ScriptType::Char, ScriptType::Char) => true,
            (ScriptType::Str, ScriptType::Str) => true,
            (ScriptType::Str, ScriptType::Char) => true,
            (ScriptType::Bool, ScriptType::Bool) => true,
            (ScriptType::Range, ScriptType::Range) => true,
            (ScriptType::List(_), ScriptType::EmptyList) => true,
            (ScriptType::List(l), ScriptType::List(r)) => l.accepts(r),
            (ScriptType::List(l), ScriptType::Range) => l.accepts(&ScriptType::Int),
            (ScriptType::Tuple(l), ScriptType::Tuple(r)) => l.accepts(r),
            (ScriptType::Tuple(l), ScriptType::RecInstance(rec)) => l.accepts(&rec.params),
            (ScriptType::UnionInstance(l), ScriptType::UnionInstance(r)) => Arc::ptr_eq(l, r),
            (ScriptType::UnionInstance(_), ScriptType::UnionVariant { .. }) => false,
            (ScriptType::EnumInstance(l), ScriptType::EnumInstance(r)) => Arc::ptr_eq(l, r),
            (ScriptType::RecInstance(l), ScriptType::RecInstance(r)) => Arc::ptr_eq(l, r),
            (ScriptType::Function(l), rhs) => {
                if let Ok(rp) = rhs.as_callable_params(&l.params)
                    && let Ok(rr) = rhs.as_callable_ret(&l.params)
                {
                    rp.accepts(&l.params) && l.ret.accepts(&rr)
                } else {
                    false
                }
            }

            // Use enum as base type
            // FIXME An enum of enums will probably fail the exact check above, and not get here.
            (lhs, ScriptType::EnumInstance(def)) => lhs.accepts(&def.base_type),

            // None passes as any Opt
            (ScriptType::Opt(_), ScriptType::None) => true,

            // XXX Need this for unify to accept [int, None], but it resolves this to None, not Opt<int>!!
            (ScriptType::None, _) => true,

            // If a function returns str?, it can also optionally call another function that
            // returns str?. This doesn't turn into "str??", it's always just a value nor no value.
            // You can't have a situation where an expression like "if x in opt" sets 'x' to
            // another opt!
            (ScriptType::Opt(l), r) => l.accepts(r.flatten()),
            (ScriptType::Fallible(vl, el), ScriptType::Fallible(vr, er)) => {
                vl.accepts(vr) && el.accepts(er)
            }

            // Allows returning the value directly from a fallible function without wrapping in Ok()
            (ScriptType::Fallible(vl, _), r) => vl.accepts(r),

            // This is somewhat questionable, but I haven't found another solution.
            // An unknown type can be passed to anything. Consider making this more limited,
            // i.e. only allowing (Opt(_), Opt(Unknown)) etc
            (_, ScriptType::Infer(_)) => true,
            (_, ScriptType::Unknown) => true,

            // Native types only accepts exact matches
            (ScriptType::Native(l), ScriptType::Native(r)) => l == r,
            (ScriptType::Native(_), _) => false,

            _ => false,
        }
    }

    pub fn flatten(&self) -> &Self {
        match self {
            ScriptType::None => &Self::Unknown,
            ScriptType::Opt(opt) => opt.flatten(),
            _ => self,
        }
    }

    pub fn is_optional(&self) -> bool {
        matches!(self, Self::None | Self::Opt(_))
    }

    pub fn is_fallible(&self) -> bool {
        matches!(self, ScriptType::Fallible(_, _))
    }

    pub fn as_optional(&self) -> ScriptType {
        if self.is_optional() {
            self.clone()
        } else {
            ScriptType::Opt(self.clone().into())
        }
    }

    pub fn as_tuple(&self) -> Option<&TupleType> {
        match &self {
            ScriptType::Tuple(tuple) => Some(tuple),
            ScriptType::RecInstance(rec) => Some(&rec.params),
            _ => None,
        }
    }

    pub fn as_readable(&self) -> Option<ScriptType> {
        if let Self::Native(ext) = self {
            ext.as_readable()
        } else {
            todo!("Called as_readable on {self}, expected an extension type")
        }
    }

    pub fn as_writable(&self) -> Option<ScriptType> {
        if let Self::Native(ext) = self {
            ext.as_writable()
        } else {
            todo!("Called as_writable on {self}, expected an extension type")
        }
    }

    pub fn as_fallible(&self) -> TypeResult<(&Self, &Self)> {
        if let Self::Fallible(inner_value, inner_type) = self {
            Ok((inner_value, inner_type))
        } else {
            Err(TypeError::invalid_argument("fallible", self.clone()))
        }
    }

    pub fn as_callable_params(&self, given_args: &TupleType) -> TypeResult<TupleType> {
        // XXX Too much cloning
        match &self {
            ScriptType::Function(fun) => Ok(fun.params.clone()),
            ScriptType::ScriptFunction(fun) => {
                if fun.is_bound {
                    // Remove first param
                    let params = TupleType::new(
                        fun.function
                            .params
                            .items()
                            .iter()
                            .skip(1)
                            .cloned()
                            .collect(),
                    );

                    Ok(params)
                } else {
                    Ok(fun.function.params.clone())
                }
            }
            ScriptType::UnionVariant { params, .. } => Ok(params.clone()),
            ScriptType::NativeFunction(func) => func.arguments_type(given_args),
            ScriptType::NativeMethodBound(method, subject_typ) => {
                method.arguments_type(subject_typ)
            }
            ScriptType::NativeTypeMethodBound(method, typedef) => method.arguments_type(typedef),
            _ => Err(TypeError::new(TypeErrorKind::InvalidCallable(self.clone()))),
        }
    }

    pub fn as_callable_ret(&self, arguments: &TupleType) -> TypeResult<ScriptType> {
        match &self {
            ScriptType::Function(fun) => Ok(ScriptType::clone(&fun.ret)),
            ScriptType::ScriptFunction(fun) => Ok(ScriptType::clone(&fun.function.ret)),
            ScriptType::UnionVariant { def, .. } => Ok(ScriptType::UnionInstance(Arc::clone(def))),
            ScriptType::NativeFunction(func) => func.return_type(arguments),
            ScriptType::NativeMethodBound(method, subject_typ) => {
                method.return_type(subject_typ, arguments)
            }
            ScriptType::NativeTypeMethodBound(method, typedef) => {
                method.return_type(typedef, arguments)
            }
            _ => Err(TypeError::new(TypeErrorKind::InvalidCallable(self.clone()))),
        }
    }

    pub(crate) fn is_none(&self) -> bool {
        matches!(self, Self::None)
    }

    pub(crate) fn is_never(&self) -> bool {
        matches!(self, Self::Never)
    }

    pub fn downcast_ext<T>(&self, expexted: impl Into<String>) -> TypeResult<&T>
    where
        T: NativeType + 'static,
    {
        if let ScriptType::Native(value) = self {
            value.as_any().downcast_ref::<T>().ok_or_else(|| {
                TypeError::new(TypeErrorKind::InvalidArgument {
                    expected: expexted.into(),
                    actual: self.clone(),
                })
            })
        } else {
            Err(TypeError::new(TypeErrorKind::InvalidArgument {
                expected: expexted.into(),
                actual: self.clone(),
            }))
        }
    }
}

impl From<&TypeDefinition> for ScriptType {
    fn from(value: &TypeDefinition) -> Self {
        match value {
            TypeDefinition::RecDefinition(def) => ScriptType::RecInstance(Arc::clone(def)),
            TypeDefinition::UnionDefinition(def) => ScriptType::UnionInstance(Arc::clone(def)),
            TypeDefinition::EnumDefinition(def) => ScriptType::EnumInstance(Arc::clone(def)),
            TypeDefinition::NativeType(n) => ScriptType::Native(n.clone()),
        }
    }
}

impl fmt::Display for ScriptType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Bool => write!(f, "bool"),
            Self::Int => write!(f, "int"),
            Self::Str => write!(f, "str"),
            Self::Char => write!(f, "char"),
            Self::UnionInstance(typ) => write!(f, "{}", typ.name.as_ref()),
            Self::UnionVariant { def, params } => {
                write!(f, "fun{params}: {}", def.name.as_ref())
            }
            Self::EnumInstance(def) => write!(f, "{}", def.name.as_ref()),
            Self::EmptyList => write!(f, "[]"),
            Self::List(inner) => write!(f, "[{inner}]"),
            Self::None => write!(f, "None"),
            Self::Opt(inner) => write!(f, "{inner}?"),
            Self::Fallible(v, e) => write!(f, "{v} ~ {e}"),
            Self::Tuple(arguments) => write!(f, "{arguments}"),
            Self::RecInstance(rec) => write!(f, "{}{}", rec.name.as_ref(), rec.params),
            Self::Function(fun) => {
                write!(f, "fun{}", fun.params)?;
                if !fun.ret.is_never() {
                    write!(f, ": {}", fun.ret)?;
                }
                Ok(())
            }
            Self::ScriptFunction(fun) => {
                write!(f, "fun{}", fun.function.params)?;
                if !fun.function.ret.is_never() {
                    write!(f, ": {}", fun.function.ret)?;
                }
                Ok(())
            }
            Self::Infer(n) => write!(f, "<{n}>"),
            Self::Unknown => write!(f, "{{unknown}}"),
            Self::Never => write!(f, "{{never}}"),
            Self::Native(e) => write!(f, "{}", e.name()),
            _ => write!(f, "{:?}", self),
        }
    }
}

#[derive(Debug)]
pub struct FunctionType {
    pub params: TupleType,
    pub ret: ScriptType,
}

impl FunctionType {
    pub fn new(params: TupleType, ret: ScriptType) -> Arc<Self> {
        Arc::new(Self { params, ret })
    }
}

#[derive(Debug)]
pub struct RecType {
    pub(crate) name: Src<Ident>,
    pub(crate) params: TupleType,
    pub(crate) attrs: TypeAttrs,
}

impl RecType {
    pub fn new(name: Src<Ident>, params: impl Into<TupleType>) -> Arc<Self> {
        Arc::new(Self {
            name,
            params: params.into(),
            attrs: TypeAttrs::new(),
        })
    }

    pub fn new_with_attrs(
        name: Src<Ident>,
        params: impl Into<TupleType>,
        attrs: impl Into<TypeAttrs>,
    ) -> Arc<Self> {
        Arc::new(Self {
            name,
            params: params.into(),
            attrs: attrs.into(),
        })
    }
}

#[derive(Debug)]
pub struct UnionType {
    pub(crate) name: Src<Ident>,
    pub(crate) variants: Vec<UnionVariantType>,
    pub(crate) attrs: TypeAttrs,
}

impl UnionType {
    pub fn new(name: Src<Ident>, variants: impl Into<Vec<UnionVariantType>>) -> Arc<Self> {
        Arc::new(Self {
            name,
            variants: variants.into(),
            attrs: TypeAttrs::new(),
        })
    }

    pub fn new_with_attrs(
        name: Src<Ident>,
        variants: impl Into<Vec<UnionVariantType>>,
        attrs: impl Into<TypeAttrs>,
    ) -> Arc<Self> {
        Arc::new(Self {
            name,
            variants: variants.into(),
            attrs: attrs.into(),
        })
    }

    pub fn find_variant(&self, name: &Ident) -> Option<(usize, &UnionVariantType)> {
        self.variants
            .iter()
            .enumerate()
            .find(|(_, v)| v.name.as_ref() == name)
    }
}

#[derive(Debug, Clone)]
pub struct UnionVariantType {
    pub(crate) name: Src<Ident>,
    pub(crate) params: Option<TupleType>,
    pub(crate) attrs: TypeAttrs,
}

impl UnionVariantType {
    pub fn new(name: Src<Ident>, params: Option<TupleType>) -> Self {
        Self {
            name,
            params,
            attrs: TypeAttrs::new(),
        }
    }

    pub fn new_with_attrs(
        name: Src<Ident>,
        params: Option<TupleType>,
        attrs: impl Into<TypeAttrs>,
    ) -> Self {
        Self {
            name,
            params,
            attrs: attrs.into(),
        }
    }
}

#[derive(Debug)]
pub struct EnumType {
    pub(crate) name: Src<Ident>,
    pub(crate) base_type: ScriptType,
    pub(crate) values: Vec<EnumValue>,
    pub(crate) attrs: TypeAttrs,
}

impl EnumType {
    pub fn new(
        name: Src<Ident>,
        base_type: ScriptType,
        values: impl Into<Vec<EnumValue>>,
    ) -> Arc<Self> {
        Arc::new(Self {
            name,
            base_type,
            values: values.into(),
            attrs: TypeAttrs::new(),
        })
    }

    pub fn new_with_attrs(
        name: Src<Ident>,
        base_type: ScriptType,
        values: impl Into<Vec<EnumValue>>,
        attrs: impl Into<TypeAttrs>,
    ) -> Arc<Self> {
        Arc::new(Self {
            name,
            base_type,
            values: values.into(),
            attrs: attrs.into(),
        })
    }

    pub fn find_value(&self, name: &Ident) -> Option<&EnumValue> {
        self.values.iter().find(|v| v.name.as_ref() == name)
    }
}

#[derive(Debug, Clone)]
pub struct EnumValue {
    pub name: Src<Ident>,
    pub value: ScriptValue,
}

#[derive(Debug, Clone)]
pub struct TupleItemType {
    pub name: Option<Src<Ident>>,
    pub value: ScriptType,
    pub attrs: TypeAttrs,
}

impl TupleItemType {
    pub fn new(name: Option<Src<Ident>>, value: ScriptType) -> Self {
        Self {
            name,
            value,
            attrs: TypeAttrs::new(),
        }
    }

    pub fn new_with_attrs(
        name: Option<Src<Ident>>,
        value: ScriptType,
        attrs: impl Into<TypeAttrs>,
    ) -> Self {
        Self {
            name,
            value,
            attrs: attrs.into(),
        }
    }

    pub fn named(name: impl Into<Ident>, value: ScriptType) -> Self {
        Self::new(Some(Src::new(name.into(), Loc::void())), value)
    }

    pub fn unnamed(value: ScriptType) -> Self {
        Self::new(None, value)
    }

    pub fn optional(name: impl Into<Ident>, value: ScriptType) -> Self {
        Self::new(
            Some(Src::new(name.into(), Loc::void())),
            ScriptType::Opt(value.into()),
        )
    }

    pub fn is_optional(&self) -> bool {
        self.value.is_optional()
    }
}

#[derive(Debug, Clone)]
pub struct TypeAttribute {
    pub(crate) name: Ident,

    // Refers to Tuple, which is a *value* (not a type), Because these expressions are
    // evaluated statically, and the result of evaluation (value) becomes part of the type.
    pub(crate) args: Option<Tuple>,
}

#[derive(Debug, Clone)]
pub struct TypeAttrs(Vec<TypeAttribute>);

impl TypeAttrs {
    pub(crate) const fn new() -> Self {
        Self(Vec::new())
    }

    pub(crate) fn iter(&self) -> slice::Iter<'_, TypeAttribute> {
        self.0.iter()
    }

    pub(crate) fn find(&self, name: &str) -> Option<&TypeAttribute> {
        self.iter().find(|a| a.name.as_str() == name)
    }
}

impl From<Vec<TypeAttribute>> for TypeAttrs {
    fn from(value: Vec<TypeAttribute>) -> Self {
        Self(value)
    }
}

#[derive(Default, Debug, Clone)]
pub struct TupleType(Vec<TupleItemType>);

impl TupleType {
    pub const fn identity() -> Self {
        Self(Vec::new())
    }

    pub fn new(args: Vec<TupleItemType>) -> Self {
        TupleType(args)
    }

    pub fn from_single(item: ScriptType) -> Self {
        Self(vec![TupleItemType::unnamed(item)])
    }

    pub fn items(&self) -> &[TupleItemType] {
        &self.0
    }

    pub fn positional(&self) -> impl Iterator<Item = &ScriptType> {
        self.0
            .iter()
            .filter(|it| it.name.is_none())
            .map(|it| &it.value)
    }

    pub fn at_pos(&self, n: usize) -> TypeResult<&ScriptType> {
        self.positional().nth(n).ok_or_else(|| {
            TypeError::new(TypeErrorKind::MissingArgument {
                name: None,
                expected: TupleType::identity(), // XXX
                actual: self.clone(),
            })
        })
    }

    pub fn single(&self) -> TypeResult<&ScriptType> {
        self.at_pos(0)
    }

    pub fn get_named(&self, name: impl Into<Ident>) -> Option<&ScriptType> {
        let key = name.into();
        self.items()
            .iter()
            .find(|a| a.name.as_ref().is_some_and(|n| n.as_ref() == &key))
            .map(|a| &a.value)
    }

    pub fn lookup_named(&self, name: impl Into<Ident>) -> Option<Src<ScriptType>> {
        let key = name.into();
        self.items().iter().find_map(|a| {
            a.name
                .as_ref()
                .filter(|n| n.as_ref() == &key)
                .map(|n| Src::new(a.value.clone(), n.loc))
        })
    }

    pub fn iter_args(&self) -> ArgsTypeIterator<'_, impl Iterator<Item = &ScriptType>> {
        ArgsTypeIterator::new(self, self.positional())
    }

    fn accepts(&self, other: &TupleType) -> bool {
        // Exact same algorithm as validate_args, but returning boolean
        // instead of Result with code reference.

        let mut args = other.iter_args();
        for par in self.0.iter() {
            let opt_arg = args.resolve(par.name.as_ref().map(Src::as_ref));

            if let Some(arg) = &opt_arg {
                if !par.value.accepts(arg) {
                    return false;
                }
            } else if !par.is_optional() {
                return false;
            }
        }

        // All positional must be consumed
        args.next_positional().is_none()
    }
}

impl fmt::Display for TupleType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        fmt_tuple(
            f,
            self.0
                .iter()
                .map(|a| (a.name.as_ref().map(Src::cloned), &a.value)),
        )
    }
}

pub struct ArgsTypeIterator<'a, I>
where
    I: Iterator<Item = &'a ScriptType>,
{
    tuple: &'a TupleType,
    positional: I,
}

impl<'a, I> ArgsTypeIterator<'a, I>
where
    I: Iterator<Item = &'a ScriptType>,
{
    pub fn new(tuple: &'a TupleType, positional: I) -> Self {
        Self { tuple, positional }
    }

    pub fn get(&mut self, name: impl Into<Ident>) -> Option<ScriptType> {
        if let Some(arg) = self.tuple.get_named(name) {
            Some(arg.clone())
        } else {
            self.next_positional()
        }
    }

    pub fn resolve(&mut self, name: Option<&Ident>) -> Option<ScriptType> {
        if let Some(name) = name {
            self.get(name)
        } else {
            self.next_positional()
        }
    }

    pub fn next_positional(&mut self) -> Option<ScriptType> {
        self.positional.next().cloned()
    }
}

#[derive(Debug, Clone)]
pub struct ScriptFunction {
    pub(crate) function: Arc<FunctionType>,
    pub(crate) source: Arc<Function>,
    pub(crate) captured_scope: Arc<Scope>,
    pub(crate) is_bound: bool,
}

impl ScriptFunction {
    pub(crate) fn to_bound(&self) -> Self {
        Self {
            is_bound: true,
            ..Self::clone(self)
        }
    }
}
