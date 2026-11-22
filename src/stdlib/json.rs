use std::{collections::HashMap, sync::Arc};

use convert_case::{Case, Casing as _};
use tinyjson::JsonValue;

use crate::{
    Builder,
    error::{ScriptError, ScriptResult, TypeResult},
    interpreter::Interpreter,
    native::NativeFunction,
    script_type::{ScriptType, TupleItemType, TupleType, TypeAttrs, UnionType, UnionVariantType},
    script_value::{ContentType, ScriptValue, Tuple, TupleItem},
    stdlib::{list::List, parse::ParseError},
    type_scope::TypeDefinition,
};

pub fn build(builder: &mut Builder) {
    builder.add_function("json", JsonFunc);

    // XXX Register parser here, instead of importing it directly from parse mod
}

struct JsonFunc;
impl NativeFunction for JsonFunc {
    fn arguments_type(&self, arguments: &TupleType) -> TypeResult<TupleType> {
        let arg = arguments.single().cloned()?;
        Ok(TupleType::from_single(arg))
    }

    fn return_type(&self, _: &TupleType) -> TypeResult<ScriptType> {
        Ok(ScriptType::Str)
    }

    fn call(&self, _: &Interpreter, arguments: &Tuple) -> ScriptResult<ScriptValue> {
        let jv = JsonValue::try_from(arguments.single()?)?;
        match jv.stringify() {
            Ok(json) => Ok(ScriptValue::string_with_type(json, ContentType::Json)),
            Err(err) => Err(ScriptError::panic(err)),
        }
    }
}

macro_rules! parse_error {
    ($($arg:tt)*) => {{
        ParseError::new(format!($($arg)*))
    }};
}

macro_rules! parse_bail {
    ($($arg:tt)*) => {{
        return Err(parse_error!($($arg)*));
    }};
}

pub(crate) fn parse_json(typedef: &TypeDefinition, input: &str) -> Result<ScriptValue, ParseError> {
    match typedef {
        TypeDefinition::RecDefinition(def) => {
            let json: JsonValue = input.parse().map_err(ParseError::new)?;
            let casing = Casing::from(&def.attrs);
            let values = parse_typed_tuple(&def.params, &json, &casing)?;

            Ok(ScriptValue::Rec {
                def: Arc::clone(def),
                value: Arc::new(values),
            })
        }
        TypeDefinition::UnionDefinition(def) => {
            let json: JsonValue = input.parse().map_err(ParseError::new)?;
            parse_union(def, &json)
        }
        TypeDefinition::EnumDefinition(e) => parse_bail!("Can't parse {}", e.name.as_str()),
        TypeDefinition::NativeType(e) => parse_bail!("Can't parse {}", e.name()),
    }
}

pub(crate) fn from_json_value(
    type_expr: &ScriptType,
    val: &JsonValue,
) -> Result<ScriptValue, ParseError> {
    let value = match type_expr {
        ScriptType::Int => {
            let n: &f64 = val
                .get()
                .ok_or_else(|| parse_error!("Expected number, found {val:?}"))?;
            ScriptValue::Int(*n as i64)
        }
        ScriptType::Bool => {
            let n: &bool = val
                .get()
                .ok_or_else(|| parse_error!("Expected number, found {val:?}"))?;
            ScriptValue::Boolean(*n)
        }
        ScriptType::Str => {
            let s: &String = val.get().ok_or_else(|| parse_error!("Expected string"))?;
            ScriptValue::string(s.clone())
        }
        ScriptType::List(inner) => {
            let val: &Vec<_> = val
                .get()
                .ok_or_else(|| parse_error!("Expected array, found {val:?}"))?;
            let items = val
                .iter()
                .map(|v| from_json_value(inner, v))
                .collect::<Result<Vec<_>, ParseError>>()?;
            let list = List::new(items);
            ScriptValue::List(Arc::new(list))
        }
        ScriptType::RecInstance(rec) => {
            let casing = Casing::from(&rec.attrs);
            let tuple = parse_typed_tuple(&rec.params, val, &casing)?;

            ScriptValue::Rec {
                def: Arc::clone(rec),
                value: Arc::new(tuple),
            }
        }
        ScriptType::UnionInstance(e) => parse_union(e, val)?,
        ScriptType::Opt(inner) => {
            if val.is_null() {
                ScriptValue::Opt(None)
            } else {
                let v = from_json_value(inner, val)?;
                ScriptValue::Opt(Some(v.into()))
            }
        }
        o => todo!("Don't know how to parse {o:?}"),
    };

    Ok(value)
}

impl TryFrom<&ScriptValue> for JsonValue {
    type Error = ScriptError;

    fn try_from(value: &ScriptValue) -> Result<Self, Self::Error> {
        let val = match value {
            ScriptValue::Boolean(b) => JsonValue::Boolean(*b),
            ScriptValue::Int(n) => JsonValue::Number(*n as f64),
            ScriptValue::String { content, .. } => JsonValue::String(content.to_string()),
            ScriptValue::Tuple(value) => serialize_tuple_values(value)?,
            ScriptValue::Rec { def, value } => {
                let casing = Casing::from(&def.attrs);
                serialize_record_values(&def.params, value, &casing)?
            }
            ScriptValue::List(l) => {
                let items: Vec<_> = l.items().iter().map(JsonValue::try_from).collect::<Result<
                    Vec<_>,
                    ScriptError,
                >>(
                )?;
                JsonValue::Array(items)
            }
            ScriptValue::Union { def, index, value } => {
                let casing = Casing::from(&def.attrs);
                let variant = &def.variants[*index];
                match UnionRepr::from(def) {
                    UnionRepr::Tagged => {
                        let name = get_json_variant_name(variant, &Casing::default())?;
                        match &variant.params {
                            None => JsonValue::String(name),
                            Some(params) => {
                                let mut map = HashMap::new();
                                map.insert(name, serialize_record_values(params, value, &casing)?);
                                JsonValue::Object(map)
                            }
                        }
                    }
                    UnionRepr::Untagged => match &variant.params {
                        None => JsonValue::Null,
                        Some(params) => serialize_record_values(params, value, &casing)?,
                    },
                }
            }
            ScriptValue::Opt(o) => match o {
                None => JsonValue::Null,
                Some(v) => JsonValue::try_from(v.as_ref())?,
            },

            _ => {
                return Err(ScriptError::panic(format!(
                    "Value is not JSON serializable: {value}"
                )));
            }
        };

        Ok(val)
    }
}

fn serialize_tuple_values(value: &Tuple) -> ScriptResult<JsonValue> {
    if value.items().iter().all(|i| i.name.is_none()) {
        serialize_array_tuple(value)
    } else {
        let mut map = HashMap::new();

        for (i, item) in value.items().iter().enumerate() {
            let name = item
                .name
                .as_ref()
                .map(|n| n.to_string())
                .unwrap_or_else(|| i.to_string());
            map.insert(name, JsonValue::try_from(&item.value)?);
        }

        Ok(JsonValue::Object(map))
    }
}

fn serialize_record_values(
    params: &TupleType,
    value: &Tuple,
    casing: &Casing,
) -> ScriptResult<JsonValue> {
    if params
        .items()
        .iter()
        .all(|i| matches!(get_json_name(i, casing), Ok(None)))
    {
        serialize_array_tuple(value)
    } else {
        let mut items = HashMap::new();

        for (i, (item, d)) in value.items().iter().zip(params.items()).enumerate() {
            let name = get_json_name(d, casing)?.unwrap_or_else(|| i.to_string());
            items.insert(name, JsonValue::try_from(&item.value)?);
        }

        Ok(JsonValue::Object(items))
    }
}

fn serialize_array_tuple(value: &Tuple) -> ScriptResult<JsonValue> {
    if value.items().len() == 1 {
        // Can we actually do this for recs in general, or only of untagged unions?
        let val = value.single()?;
        JsonValue::try_from(val)
    } else {
        let mut list = Vec::new();

        for item in value.items().iter() {
            list.push(JsonValue::try_from(&item.value)?);
        }

        Ok(JsonValue::Array(list))
    }
}

fn parse_typed_tuple(
    params: &TupleType,
    val: &JsonValue,
    casing: &Casing,
) -> Result<Tuple, ParseError> {
    if params
        .items()
        .iter()
        .all(|i| matches!(get_json_name(i, casing), Ok(None)))
    {
        if params.items().len() == 1 {
            let p = params.single().unwrap();
            let v = from_json_value(p, val)?;
            Ok(Tuple::new(vec![TupleItem::unnamed(v)]))
        } else {
            parse_array_tuple(params, val)
        }
    } else {
        let obj: &HashMap<_, _> = val
            .get()
            .ok_or_else(|| parse_error!("Expected a JSON object"))?;

        let mut values = Vec::new();
        for (i, d) in params.items().iter().enumerate() {
            let name = get_json_name(d, casing)
                .map_err(|_| parse_error!("Invalid JSON attribute"))?
                .unwrap_or_else(|| i.to_string());
            let val = obj
                .get(name.as_str())
                .ok_or_else(|| parse_error!("Attribute '{name}' not found"))?;
            values.push(TupleItem::new(
                d.name.clone(),
                from_json_value(&d.value, val)?,
            ));
        }

        Ok(Tuple::new(values))
    }
}

fn parse_array_tuple(params: &TupleType, val: &JsonValue) -> Result<Tuple, ParseError> {
    let arr: &Vec<_> = val
        .get()
        .ok_or_else(|| parse_error!("Expected a JSON array"))?;

    let mut values = Vec::new();

    // FIXME Assert length, and zip

    for (i, d) in params.items().iter().enumerate() {
        let val = arr
            .get(i)
            .ok_or_else(|| parse_error!("Attribute '{i}' not found"))?;
        values.push(TupleItem::unnamed(from_json_value(&d.value, val)?));
    }

    Ok(Tuple::new(values))
}

fn parse_union(def: &Arc<UnionType>, val: &JsonValue) -> Result<ScriptValue, ParseError> {
    let casing = Casing::from(&def.attrs);
    match UnionRepr::from(def) {
        UnionRepr::Tagged => parse_tagged_union(def, val, &casing),
        UnionRepr::Untagged => parse_untagged_union(def, val, &casing),
    }
}

fn parse_untagged_union(
    def: &Arc<UnionType>,
    val: &JsonValue,
    casing: &Casing,
) -> Result<ScriptValue, ParseError> {
    for (i, var) in def.variants.iter().enumerate() {
        if let Some(params) = &var.params {
            if let Ok(t) = parse_typed_tuple(params, val, casing) {
                return Ok(ScriptValue::Union {
                    def: Arc::clone(def),
                    index: i,
                    value: Arc::new(t),
                });
            }
        } else if val.is_null() {
            // null matches empty variants (e.g. Rust None variant of Option)
            // TODO Validate that each variant has different type when using untagged
            return Ok(ScriptValue::Union {
                def: Arc::clone(def),
                index: i,
                value: Arc::new(Tuple::identity()),
            });
        }
    }

    parse_bail!(
        "No matching variant found for {} in {}",
        val.stringify().unwrap_or_default(),
        def.name.as_ref()
    );
}

fn parse_tagged_union(
    def: &Arc<UnionType>,
    val: &JsonValue,
    casing: &Casing,
) -> Result<ScriptValue, ParseError> {
    match val {
        JsonValue::String(s) => {
            let Some((i, var)) = lookup_union_variant(def, s) else {
                parse_bail!("Variant not found: {}", s);
            };

            if var.params.is_some() {
                parse_bail!("Missing values for variant: {}", s);
            }

            Ok(ScriptValue::Union {
                def: Arc::clone(def),
                index: i,
                value: Arc::new(Tuple::identity()),
            })
        }
        JsonValue::Object(o) => {
            if o.len() != 1 {
                parse_bail!("Expected exactly one variant for: {}", def.name.as_ref());
            }

            let Some((name, value)) = o.iter().next() else {
                parse_bail!("Expected variant name");
            };

            let Some((i, var)) = lookup_union_variant(def, name) else {
                parse_bail!("Variant not found: {}", name);
            };

            match &var.params {
                None => {
                    parse_bail!("Unexpected values for variant: {}", name);
                }
                Some(params) => {
                    let tuple = parse_typed_tuple(params, value, casing)?;

                    Ok(ScriptValue::Union {
                        def: Arc::clone(def),
                        index: i,
                        value: Arc::new(tuple),
                    })
                }
            }
        }
        _ => parse_bail!("Unexpected value for union"),
    }
}

fn lookup_union_variant<'a>(
    def: &'a UnionType,
    name: &str,
) -> Option<(usize, &'a UnionVariantType)> {
    def.variants
        .iter()
        .enumerate()
        .find(|(_, v)| get_json_variant_name(v, &Casing::default()).is_ok_and(|n| n == name))
}

fn get_json_name(expr: &TupleItemType, casing: &Casing) -> ScriptResult<Option<String>> {
    let name_arg = expr
        .attrs
        .find("json")
        .and_then(|a| a.args.as_ref().and_then(|t| t.iter_args().get("name")));

    let name = if let Some(val) = name_arg {
        Some(val.as_string()?.to_string())
    } else {
        expr.name.as_ref().map(|n| casing.apply(n.as_str()))
    };

    Ok(name)
}

fn get_json_variant_name(var: &UnionVariantType, casing: &Casing) -> ScriptResult<String> {
    let name_arg = var
        .attrs
        .find("json")
        .and_then(|a| a.args.as_ref().and_then(|t| t.iter_args().get("name")));

    let name = if let Some(val) = name_arg {
        val.as_string()?.to_string()
    } else {
        casing.apply(var.name.as_str())
    };

    Ok(name)
}

#[derive(Default, Clone)]
struct Casing<'a>(Option<Case<'a>>);

impl Casing<'_> {
    fn from(attrs: &TypeAttrs) -> Self {
        let casing = attrs
            .find("json")
            .and_then(|a| a.args.as_ref().and_then(|t| t.get_named("casing")));

        if let Some(casing) = casing {
            match casing.as_string().unwrap().as_ref() {
                "kebab" => Self(Some(Case::Kebab)),
                "camel" => Self(Some(Case::Camel)),
                "pascal" => Self(Some(Case::Pascal)),
                x => unimplemented!("error handling, casing = {x}"),
            }
        } else {
            Self(None)
        }
    }

    fn apply(&self, name: &str) -> String {
        if let Some(case) = self.0 {
            name.to_case(case)
        } else {
            name.into()
        }
    }
}

enum UnionRepr {
    Tagged,
    Untagged,
    // TODO (Rust)
    // InternallyTagged(tag)
    // AdjacentlyTagged(tag, content)
}

impl UnionRepr {
    fn from(def: &UnionType) -> Self {
        let union_repr = def.attrs.find("json").and_then(|a| {
            a.args
                .as_ref()
                .and_then(|t| t.iter_args().get("union_repr"))
        });

        if let Some(repr) = union_repr {
            match repr.as_string().unwrap().as_ref() {
                "untagged" => Self::Untagged,
                "tagged" => Self::Tagged,
                x => unimplemented!("error handling, repr = {x}"),
            }
        } else {
            Self::Tagged
        }
    }
}
