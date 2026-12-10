// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! robo: The schema file format written by `humility temperance list --json`,
//! and the comparison used by `humility temperance diff`.
//!
//! robo: Tasks, interfaces, and methods are stored in maps keyed by name, so
//! the output is in a stable order, and changes to a checked-in file are easy
//! to read in a diff.
//!
//! robo: Methods refer to their request and response types by key, a hash of
//! the type's schema. Each interface's `types` describes those types, and the
//! structs and enums they contain, as pseudocode. The keys are what is
//! compared: the pseudocode is only there to be read, and can't be turned back
//! into a schema.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use anyhow::{Context, Result, anyhow, bail};
use postcard_schema::key::{Key, OwnedItem};
use postcard_schema::schema::OwnedDataModelType;
use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;
use temperance::flat::OwnedInterfaceInfo;

/// robo: Version of the schema file format. Files with any other version are
/// rejected, rather than possibly being misread.
///
/// robo: Version 1 was the uninterned format of `humility nprpc list --json`.
pub const SCHEMA_FILE_VERSION: u32 = 4;

/// robo: A schema file: its metadata, and all exposed interfaces in an archive
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SchemaFile {
    pub metadata: Metadata,
    pub body: Body,
}

/// robo: Information about the schema file and the archive it came from
///
/// robo: This is not compared by `diff`. Fields that change on every build,
/// such as the git revision or image ID, are left out, so that a checked-in
/// file only changes when the interfaces do.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Metadata {
    pub version: u32,
    pub name: String,
    pub board: String,
}

/// robo: All exposed interfaces in an archive, by task name
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Body {
    pub tasks: BTreeMap<String, TaskSchema>,
}

/// robo: The interfaces exposed by one task, by interface name
///
/// robo: `port` is the task's socket from the manifest, if it has one. It is
/// included because changing it breaks clients just as changing a method does.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TaskSchema {
    pub port: Option<u16>,
    pub interfaces: BTreeMap<String, InterfaceSchema>,
}

/// robo: One interface: its wire version, its methods by full name, and the
/// types they use
///
/// robo: `types` is sorted by key, with one key per entry. The maximum request
/// and response sizes are not stored, as they follow from the types, which
/// this file doesn't have.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct InterfaceSchema {
    pub wire_version: u8,
    #[serde(serialize_with = "method_per_line")]
    pub methods: BTreeMap<String, MethodSchema>,
    #[serde(serialize_with = "type_per_line")]
    pub types: Vec<BTreeMap<TypeKey, String>>,
}

/// robo: One method's key, and the keys of its types
///
/// robo: The key is a hash of the method's name and both schemas, as 16 hex
/// digits, in the same form as `humility temperance list`. It is stored as a
/// string as some JSON readers can't represent a `u64` exactly. How it is
/// computed depends on the interface's wire version.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MethodSchema {
    pub key: String,
    pub rqst: TypeKey,
    pub resp: TypeKey,
}

/// robo: A type's key: the hash of only its schema, as 16 hex digits
///
/// robo: This uses the same hash and options as method keys (with max
/// lengths), so two types have the same key exactly when they encode the same.
pub type TypeKey = String;

/// robo: The key of `ty`
fn type_key(ty: &OwnedDataModelType) -> TypeKey {
    let key = Key::new_owned(
        &temperance::interface::KEY_OPTIONS,
        &[OwnedItem::Schema(ty)],
    );
    format!("{:016x}", u64::from_le_bytes(key.to_bytes()))
}

/// robo: One of a method's types: its key, and its pseudocode
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeRef<'a> {
    pub key: &'a str,
    pub pseudocode: &'a str,
}

impl fmt::Display for TypeRef<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} ({})", self.pseudocode, self.key)
    }
}

/// robo: A method of an [`InterfaceSchema`], with its types looked up
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedMethod<'a> {
    pub key: &'a str,
    pub request: TypeRef<'a>,
    pub response: TypeRef<'a>,
}

/// robo: Compact JSON, which serde_json's pretty printer writes as-is
fn raw<T: Serialize, E: serde::ser::Error>(v: &T) -> Result<Box<RawValue>, E> {
    serde_json::to_string(v).and_then(RawValue::from_string).map_err(E::custom)
}

/// robo: Serializes methods with each one on its own line, even when the rest
/// of the file is pretty-printed.
///
/// robo: Pretty-printed entries take several lines each, most of the file.
/// Each one's compact JSON is embedded as a [`RawValue`], which serde_json's
/// pretty printer writes as-is. Deserializing is unaffected.
fn method_per_line<S: serde::Serializer>(
    methods: &BTreeMap<String, MethodSchema>,
    s: S,
) -> Result<S::Ok, S::Error> {
    methods
        .iter()
        .map(|(name, m)| Ok((name, raw(m)?)))
        .collect::<Result<BTreeMap<_, _>, S::Error>>()?
        .serialize(s)
}

/// robo: Serializes types with each one on its own line, see
/// [`method_per_line`]
fn type_per_line<S: serde::Serializer>(
    types: &[BTreeMap<TypeKey, String>],
    s: S,
) -> Result<S::Ok, S::Error> {
    types.iter().map(raw).collect::<Result<Vec<_>, S::Error>>()?.serialize(s)
}

impl Metadata {
    /// robo: Metadata for the current [`SCHEMA_FILE_VERSION`]
    pub fn new(name: &str, board: &str) -> Self {
        Self {
            version: SCHEMA_FILE_VERSION,
            name: name.to_string(),
            board: board.to_string(),
        }
    }

    /// robo: Returns an error if this is not the current
    /// [`SCHEMA_FILE_VERSION`].
    fn check_version(&self) -> Result<()> {
        if self.version != SCHEMA_FILE_VERSION {
            bail!(
                "unsupported schema file version {} (expected {})",
                self.version,
                SCHEMA_FILE_VERSION
            );
        }
        Ok(())
    }
}

impl InterfaceSchema {
    /// robo: Describes the types of `iface`
    ///
    /// robo: `types` has each method's request and response type, and every
    /// struct and enum inside them, as their pseudocode only names those.
    ///
    /// robo: Type names are not part of a type's key, so types that differ only
    /// in their names share a key. Its entry lists all of them, separated by
    /// ` | `.
    pub fn new(iface: &OwnedInterfaceInfo) -> Result<Self> {
        // robo: Type names aren't hashed, so types that differ only in their
        // names have the same key; each key keeps every pseudocode.
        let mut types = BTreeMap::<TypeKey, BTreeSet<String>>::new();
        let mut add = |ty: &OwnedDataModelType| {
            let key = type_key(ty);
            types.entry(key.clone()).or_default().insert(ty.to_pseudocode());
            key
        };

        let mut methods = BTreeMap::new();
        for m in &iface.methods {
            for ty in [&m.req_schema, &m.resp_schema] {
                for used in ty.all_used_types() {
                    if matches!(
                        used,
                        OwnedDataModelType::Struct { .. }
                            | OwnedDataModelType::Enum { .. }
                    ) {
                        add(&used);
                    }
                }
            }
            let key = u64::from_le_bytes(m.key.to_bytes());
            let method = MethodSchema {
                key: format!("{key:016x}"),
                rqst: add(&m.req_schema),
                resp: add(&m.resp_schema),
            };
            if methods.insert(m.name.clone(), method).is_some() {
                bail!("method {} appears more than once", m.name);
            }
        }
        let types = types
            .into_iter()
            .map(|(k, names)| {
                let names = names.into_iter().collect::<Vec<_>>();
                [(k, names.join(" | "))].into()
            })
            .collect();
        Ok(Self { wire_version: iface.wire_version.to_u8(), methods, types })
    }

    /// robo: The pseudocode of each type, by key
    ///
    /// robo: Fails if an entry of `types` doesn't have exactly one key, or a
    /// key appears more than once.
    pub fn types(&self) -> Result<BTreeMap<&str, &str>> {
        let mut out = BTreeMap::new();
        for entry in &self.types {
            let mut it = entry.iter();
            let (Some((key, pseudo)), None) = (it.next(), it.next()) else {
                bail!("each entry of `types` must have exactly one key");
            };
            if out.insert(key.as_str(), pseudo.as_str()).is_some() {
                bail!("type {key} appears more than once");
            }
        }
        Ok(out)
    }

    /// robo: Looks up each method's types
    ///
    /// robo: Every type a method uses must be in `types`.
    pub fn resolve<'a>(
        &'a self,
    ) -> Result<BTreeMap<&'a str, ResolvedMethod<'a>>> {
        let types = self.types()?;
        let lookup = |key: &'a str| -> Result<TypeRef<'a>> {
            let pseudocode = types
                .get(key)
                .copied()
                .ok_or_else(|| anyhow!("unknown type {key}"))?;
            Ok(TypeRef { key, pseudocode })
        };
        self.methods
            .iter()
            .map(|(name, m)| {
                let resolved = ResolvedMethod {
                    key: &m.key,
                    request: lookup(&m.rqst)?,
                    response: lookup(&m.resp)?,
                };
                Ok((name.as_str(), resolved))
            })
            .collect()
    }
}

impl SchemaFile {
    /// robo: Builds a schema file from loaded interfaces, using `port` to find
    /// each task's port.
    ///
    /// robo: Returns an error if a task has two interfaces with the same name,
    /// or an interface has two methods with the same name, as only one of each
    /// could be stored.
    pub fn new(
        metadata: Metadata,
        ifaces: &[(String, OwnedInterfaceInfo)],
        port: impl Fn(&str) -> Option<u16>,
    ) -> Result<Self> {
        let mut tasks = BTreeMap::<String, TaskSchema>::new();
        for (task, iface) in ifaces {
            let t = tasks.entry(task.clone()).or_insert_with(|| TaskSchema {
                port: port(task),
                interfaces: BTreeMap::new(),
            });
            let schema = InterfaceSchema::new(iface)
                .with_context(|| format!("{task}/{}", iface.name))?;
            if t.interfaces.insert(iface.name.clone(), schema).is_some() {
                bail!(
                    "interface {} appears more than once in {task}",
                    iface.name
                );
            }
        }
        Ok(Self { metadata, body: Body { tasks } })
    }

    /// robo: Serializes as pretty-printed JSON, with a trailing newline.
    pub fn to_json(&self) -> Result<Vec<u8>> {
        let mut out = serde_json::to_vec_pretty(self)?;
        out.push(b'\n');
        Ok(out)
    }

    /// robo: Parses a JSON schema file, checking its version and that every
    /// interface's methods can be looked up in its table.
    pub fn from_json(json: &[u8]) -> Result<Self> {
        let file: Self = serde_json::from_slice(json)?;
        file.metadata.check_version()?;
        for (task, t) in &file.body.tasks {
            for (name, iface) in &t.interfaces {
                iface.resolve().with_context(|| format!("{task}/{name}"))?;
            }
        }
        Ok(file)
    }

    /// robo: Removes all tasks except `task`, so a file can be compared against
    /// an archive loaded with `-t`.
    pub fn retain_task(&mut self, task: &str) {
        self.body.tasks.retain(|name, _| name == task);
    }
}

/// robo: How an item differs between two schema files
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ChangeKind {
    /// robo: With a description of what was added, for types
    Added(Option<String>),
    /// robo: With a description of what was removed, for types
    Removed(Option<String>),
    Changed {
        field: &'static str,
        old: String,
        new: String,
    },
}

/// robo: One difference between two schema files
///
/// robo: `path` names the item as `task`, `task/interface`, or
/// `task/interface/method`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Change {
    pub path: String,
    pub kind: ChangeKind,
}

impl fmt::Display for Change {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            ChangeKind::Added(None) => write!(f, "+ {}", self.path),
            ChangeKind::Removed(None) => write!(f, "- {}", self.path),
            ChangeKind::Added(Some(what)) => {
                write!(f, "+ {}: {what}", self.path)
            }
            ChangeKind::Removed(Some(what)) => {
                write!(f, "- {}: {what}", self.path)
            }
            ChangeKind::Changed { field, old, new } => {
                writeln!(f, "~ {} ({field})", self.path)?;
                writeln!(f, "    old: {old}")?;
                write!(f, "    new: {new}")
            }
        }
    }
}

/// robo: Compares the bodies of two schema files, returning every difference.
///
/// robo: Items are matched by name, and types by key. An item that only exists
/// in one file is reported as added or removed, without also reporting its
/// contents, except that types show their pseudocode. Methods are compared by
/// their key and their types' keys. The metadata is not compared.
pub fn diff(old: &SchemaFile, new: &SchemaFile) -> Result<Vec<Change>> {
    let mut out = vec![];
    let (old, new) = (&old.body, &new.body);
    diff_maps(&old.tasks, &new.tasks, "", &mut out, diff_task)?;
    Ok(out)
}

fn diff_task(
    path: &str,
    old: &TaskSchema,
    new: &TaskSchema,
    out: &mut Vec<Change>,
) -> Result<()> {
    changed(path, "port", &old.port, &new.port, out);
    diff_maps(&old.interfaces, &new.interfaces, path, out, diff_iface)
}

fn diff_iface(
    path: &str,
    old: &InterfaceSchema,
    new: &InterfaceSchema,
    out: &mut Vec<Change>,
) -> Result<()> {
    changed(path, "wire_version", &old.wire_version, &new.wire_version, out);
    let old_types = old.types().with_context(|| format!("old {path}"))?;
    let new_types = new.types().with_context(|| format!("new {path}"))?;
    for (key, pseudo) in &old_types {
        if !new_types.contains_key(key) {
            out.push(Change {
                path: format!("{path}/types/{key}"),
                kind: ChangeKind::Removed(Some(pseudo.to_string())),
            });
        }
    }
    for (key, pseudo) in &new_types {
        if !old_types.contains_key(key) {
            out.push(Change {
                path: format!("{path}/types/{key}"),
                kind: ChangeKind::Added(Some(pseudo.to_string())),
            });
        }
    }
    let old = old.resolve().with_context(|| format!("old {path}"))?;
    let new = new.resolve().with_context(|| format!("new {path}"))?;
    diff_maps(&old, &new, path, out, diff_method)
}

fn diff_method(
    path: &str,
    old: &ResolvedMethod<'_>,
    new: &ResolvedMethod<'_>,
    out: &mut Vec<Change>,
) -> Result<()> {
    changed(path, "key", &old.key, &new.key, out);
    for (field, old, new) in [
        ("request", &old.request, &new.request),
        ("response", &old.response, &new.response),
    ] {
        // robo: The pseudocode is not compared, only the key.
        if old.key != new.key {
            out.push(Change {
                path: path.to_string(),
                kind: ChangeKind::Changed {
                    field,
                    old: old.to_string(),
                    new: new.to_string(),
                },
            });
        }
    }
    Ok(())
}

fn changed<T: PartialEq + fmt::Debug>(
    path: &str,
    field: &'static str,
    old: &T,
    new: &T,
    out: &mut Vec<Change>,
) {
    if old != new {
        out.push(Change {
            path: path.to_string(),
            kind: ChangeKind::Changed {
                field,
                old: format!("{old:?}"),
                new: format!("{new:?}"),
            },
        });
    }
}

fn diff_maps<K: AsRef<str> + Ord, T>(
    old: &BTreeMap<K, T>,
    new: &BTreeMap<K, T>,
    prefix: &str,
    out: &mut Vec<Change>,
    inner: fn(&str, &T, &T, &mut Vec<Change>) -> Result<()>,
) -> Result<()> {
    let join = |name: &K| {
        let name = name.as_ref();
        if prefix.is_empty() {
            name.to_string()
        } else {
            format!("{prefix}/{name}")
        }
    };
    for (name, o) in old {
        match new.get(name) {
            Some(n) => inner(&join(name), o, n, out)?,
            None => out.push(Change {
                path: join(name),
                kind: ChangeKind::Removed(None),
            }),
        }
    }
    for name in new.keys().filter(|name| !old.contains_key(*name)) {
        out.push(Change { path: join(name), kind: ChangeKind::Added(None) });
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use postcard_schema::key::Key;
    use postcard_schema::schema::{OwnedData, OwnedNamedField};
    use temperance::flat::OwnedMethodInfo;

    use OwnedDataModelType as Ty;

    fn method(name: &str, key: u8, req: Ty) -> OwnedMethodInfo {
        OwnedMethodInfo {
            name: name.to_string(),
            key: Key::from_bytes([key; 8]),
            req_schema: req,
            resp_schema: Ty::Unit,
        }
    }

    fn file(methods: Vec<OwnedMethodInfo>) -> SchemaFile {
        let iface = OwnedInterfaceInfo {
            name: "iface".to_string(),
            wire_version: temperance::wire::WireVersion::V2,
            max_request_size: None,
            max_response_size: None,
            methods,
        };
        SchemaFile::new(
            Metadata::new("app", "board"),
            &[("task".to_string(), iface)],
            |_| Some(5501),
        )
        .unwrap()
    }

    fn iface(f: &SchemaFile) -> &InterfaceSchema {
        &f.body.tasks["task"].interfaces["iface"]
    }

    #[test]
    fn identical() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        assert!(diff(&a, &a.clone()).unwrap().is_empty());
    }

    #[test]
    fn json_roundtrip() {
        let a = file(vec![method("a/m", 1, Ty::U8), method("a/n", 2, Ty::U16)]);
        let json = a.to_json().unwrap();
        assert_eq!(SchemaFile::from_json(&json).unwrap(), a);
    }

    #[test]
    fn types_are_stored_once() {
        let a = file(vec![method("a/m", 1, Ty::U8), method("a/n", 2, Ty::U8)]);
        let iface = iface(&a);
        // robo: `U8` and `()`, each once
        assert_eq!(iface.types.len(), 2);
        assert_eq!(
            iface.methods["a/m"],
            MethodSchema {
                key: "0101010101010101".into(),
                ..iface.methods["a/n"].clone()
            }
        );
    }

    /// robo: `struct Foo { a: <ty> }`
    fn foo(ty: Ty) -> Ty {
        Ty::Struct {
            name: "Foo".into(),
            data: OwnedData::Struct(
                [OwnedNamedField { name: "a".into(), ty }].into(),
            ),
        }
    }

    #[test]
    fn types_are_pseudocode() {
        let req = Ty::Option(Box::new(foo(Ty::U8)));
        let a = file(vec![method("a/m", 1, req.clone())]);
        let json = String::from_utf8(a.to_json().unwrap()).unwrap();
        let line = |l: String| json.lines().any(|j| j.trim() == l);
        // robo: The request, the struct inside it, and the `()` response
        let entry = |ty: &Ty| {
            format!(r#"{{"{}":"{}"}}"#, type_key(ty), ty.to_pseudocode())
        };
        assert_eq!(iface(&a).types.len(), 3);
        let entries = [entry(&req), entry(&foo(Ty::U8)), entry(&Ty::Unit)];
        for e in entries {
            assert!(line(e.clone()) || line(e + ","), "{json}");
        }
        assert!(json.contains("struct Foo { a: u8 }"), "{json}");
        let m = &iface(&a).methods["a/m"];
        assert!(line(format!(
            r#""a/m": {{"key":"0101010101010101","rqst":"{}","resp":"{}"}}"#,
            m.rqst, m.resp
        )));
    }

    #[test]
    fn renamed_types_share_a_key() {
        let bar = match foo(Ty::U8) {
            Ty::Struct { data, .. } => Ty::Struct { name: "Bar".into(), data },
            _ => unreachable!(),
        };
        assert_eq!(type_key(&bar), type_key(&foo(Ty::U8)));
        let a = file(vec![
            method("a/m", 1, foo(Ty::U8)),
            method("a/n", 2, bar.clone()),
        ]);
        let iface = iface(&a);
        assert_eq!(iface.methods["a/m"].rqst, iface.methods["a/n"].rqst);
        assert_eq!(
            iface.types().unwrap()[iface.methods["a/m"].rqst.as_str()],
            "struct Bar { a: u8 } | struct Foo { a: u8 }"
        );
    }

    #[test]
    fn method_order_does_not_matter() {
        let a = file(vec![method("a/m", 1, Ty::U8), method("a/n", 2, Ty::U16)]);
        let b = file(vec![method("a/n", 2, Ty::U16), method("a/m", 1, Ty::U8)]);
        assert_eq!(a, b);
    }

    #[test]
    fn rejects_other_versions() {
        let mut a = file(vec![]);
        a.metadata.version = SCHEMA_FILE_VERSION + 1;
        let json = a.to_json().unwrap();
        assert!(SchemaFile::from_json(&json).is_err());
    }

    fn edit_json(a: &SchemaFile, from: &str, to: &str) -> Vec<u8> {
        let json = String::from_utf8(a.to_json().unwrap()).unwrap();
        assert!(json.contains(from), "{json}");
        json.replacen(from, to, 1).into_bytes()
    }

    #[test]
    fn rejects_unknown_type() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        let rqst = &iface(&a).methods["a/m"].rqst;
        let json =
            edit_json(&a, &format!(r#""rqst":"{rqst}""#), r#""rqst":"00""#);
        assert!(SchemaFile::from_json(&json).is_err());
    }

    #[test]
    fn edited_pseudocode_is_not_a_change() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        let json = edit_json(&a, r#":"u8"}"#, r#":"u16"}"#);
        let b = SchemaFile::from_json(&json).unwrap();
        assert!(diff(&a, &b).unwrap().is_empty());
    }

    #[test]
    fn added_is_reported() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        let b = file(vec![method("a/m", 1, Ty::U8), method("a/n", 2, Ty::U8)]);
        assert_eq!(
            diff(&a, &b).unwrap(),
            [Change {
                path: "task/iface/a/n".into(),
                kind: ChangeKind::Added(None)
            }]
        );
    }

    #[test]
    fn removed_is_reported() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        let b = file(vec![]);
        let (u8, unit) = (type_key(&Ty::U8), type_key(&Ty::Unit));
        // robo: Its types go with it, as nothing else uses them.
        assert_eq!(
            summary(&diff(&a, &b).unwrap()),
            [
                format!("- task/iface/types/{u8}"),
                format!("- task/iface/types/{unit}"),
                "- task/iface/a/m".into(),
            ]
        );
    }

    fn summary(changes: &[Change]) -> Vec<String> {
        changes
            .iter()
            .map(|c| match &c.kind {
                ChangeKind::Added(_) => format!("+ {}", c.path),
                ChangeKind::Removed(_) => format!("- {}", c.path),
                ChangeKind::Changed { field, .. } => {
                    format!("~ {} {field}", c.path)
                }
            })
            .collect()
    }

    #[test]
    fn changed_is_reported() {
        let a = file(vec![method("a/m", 1, Ty::U8)]);
        let b = file(vec![method("a/m", 2, Ty::U16)]);
        let (u8, u16) = (type_key(&Ty::U8), type_key(&Ty::U16));
        assert_eq!(
            summary(&diff(&a, &b).unwrap()),
            [
                format!("- task/iface/types/{u8}"),
                format!("+ task/iface/types/{u16}"),
                "~ task/iface/a/m key".into(),
                "~ task/iface/a/m request".into(),
            ]
        );
    }

    #[test]
    fn contained_change_is_reported() {
        // robo: The request's pseudocode is the same, `Option<Foo>`, but its
        // key changes with `Foo`'s.
        let old = Ty::Option(Box::new(foo(Ty::U8)));
        let new = Ty::Option(Box::new(foo(Ty::U16)));
        assert_eq!(old.to_pseudocode(), new.to_pseudocode());
        let a = file(vec![method("a/m", 1, old.clone())]);
        let b = file(vec![method("a/m", 1, new.clone())]);
        let changes = diff(&a, &b).unwrap();
        let mut types = changes
            .iter()
            .filter_map(|c| match &c.kind {
                ChangeKind::Added(Some(p)) => Some(format!("+ {p}")),
                ChangeKind::Removed(Some(p)) => Some(format!("- {p}")),
                _ => None,
            })
            .collect::<Vec<_>>();
        types.sort();
        let mut expected = [
            format!("- {}", old.to_pseudocode()),
            "- struct Foo { a: u8 }".to_string(),
            format!("+ {}", new.to_pseudocode()),
            "+ struct Foo { a: u16 }".to_string(),
        ];
        expected.sort();
        assert_eq!(types, expected);
        assert!(summary(&changes).contains(&"~ task/iface/a/m request".into()));
    }

    #[test]
    fn port_and_wire_changes_are_reported() {
        let a = file(vec![]);
        let mut b = a.clone();
        let t = b.body.tasks.get_mut("task").unwrap();
        t.port = Some(5502);
        t.interfaces.get_mut("iface").unwrap().wire_version = 1;
        let paths = diff(&a, &b)
            .unwrap()
            .into_iter()
            .map(|c| c.path)
            .collect::<Vec<_>>();
        assert_eq!(paths, ["task", "task/iface"]);
    }
}
