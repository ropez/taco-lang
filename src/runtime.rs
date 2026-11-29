use std::collections::HashMap;

use crate::{
    ident::{Ident, global},
    native::{NativeMethodRef, NativeTypeMethodRef},
    script_type::ScriptType,
    script_value::ScriptValue,
    type_scope::TypeDefinition,
};

#[derive(Clone, Default)]
pub struct Runtime {
    pub types: HashMap<Ident, TypeDefinition>,
    pub global_types: HashMap<Ident, ScriptType>,
    pub global_values: HashMap<Ident, ScriptValue>,

    pub methods: HashMap<(Ident, Ident), NativeMethodRef>,
    pub type_methods: HashMap<Ident, NativeTypeMethodRef>,
}

impl Runtime {
    pub(crate) fn with_types(self, types: HashMap<Ident, TypeDefinition>) -> Self {
        Self { types, ..self }
    }

    pub(crate) fn with_globals(
        self,
        global_types: HashMap<Ident, ScriptType>,
        global_values: HashMap<Ident, ScriptValue>,
    ) -> Self {
        Self {
            global_types,
            global_values,
            ..self
        }
    }

    pub(crate) fn with_methods(self, methods: HashMap<(Ident, Ident), NativeMethodRef>) -> Self {
        Self { methods, ..self }
    }

    pub(crate) fn with_type_methods(
        self,
        type_methods: HashMap<Ident, NativeTypeMethodRef>,
    ) -> Self {
        Self {
            type_methods,
            ..self
        }
    }

    pub(crate) fn get_method(&self, ns: &Ident, name: &Ident) -> Option<NativeMethodRef> {
        self.methods.get(&(ns.clone(), name.clone())).cloned()
    }

    pub(crate) fn lookup_type_method(
        &self,
        subject: &ScriptType,
        name: &Ident,
    ) -> Option<NativeMethodRef> {
        let ns = match subject {
            ScriptType::Int => global::INT.into(),
            ScriptType::Str => global::STRING.into(),
            ScriptType::Range => global::RANGE.into(),
            ScriptType::RecInstance(_) => global::REC.into(),
            ScriptType::UnionInstance(_) => global::UNION.into(),
            ScriptType::Tuple(_) => global::TUPLE.into(),
            ScriptType::EmptyList | ScriptType::List(_) => global::LIST.into(),
            ScriptType::None | ScriptType::Opt(_) => global::OPT.into(),
            ScriptType::Fallible(_, _) => global::FALLIBLE.into(),
            ScriptType::Unknown => return None,
            ScriptType::Native(ext) => return ext.get_method(name),
            _ => todo!("NS for {subject}"),
        };

        self.get_method(&ns, name)
    }

    pub(crate) fn lookup_value_method(
        &self,
        subject: &ScriptValue,
        name: &Ident,
    ) -> Option<NativeMethodRef> {
        let ns = match subject {
            ScriptValue::Int(_) => global::INT.into(),
            ScriptValue::String { .. } => global::STRING.into(),
            ScriptValue::Range(_, _) => global::RANGE.into(),
            ScriptValue::List(_) => global::LIST.into(),
            ScriptValue::Tuple(_) => global::TUPLE.into(),
            ScriptValue::Rec { .. } => global::REC.into(),
            ScriptValue::Union { .. } => global::UNION.into(),
            ScriptValue::Opt(_) => global::OPT.into(),
            ScriptValue::Fallible(_) => global::FALLIBLE.into(),
            ScriptValue::Native(typ, _) => return typ.get_method(name),
            _ => todo!("NS for {subject}"),
        };

        self.get_method(&ns, name)
    }

    pub(crate) fn get_type_method(&self, name: &Ident) -> Option<NativeTypeMethodRef> {
        self.type_methods.get(name).cloned()
    }
}
