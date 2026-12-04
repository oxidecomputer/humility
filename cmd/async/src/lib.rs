// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! ## `humility async`
//!
//! `humility async` shows what each async task in a Hubris task using the
//! `hubris-async` executor is waiting on. To Humility, such a task looks
//! like any other server blocked in `recv`, however many async tasks it's
//! running; this looks inside it.
//!
//! For each async task, it prints the task's header (whether it's ready to
//! run, and the deadline and notifications it's waiting for), then an
//! "await tree": the `.await` each `async fn` is suspended at, and what it's
//! awaiting there, down to the leaf futures. A `select` shows each of its
//! branches. A future behind a `dyn Future` pointer shows as `dyn Future`,
//! with its address and vtable, since its concrete type isn't known. Any
//! other future it doesn't recognize, such as a hand-written one, shows as
//! its type name, with any futures inside it that it does recognize.
//!
//! ```console
//! $ humility async
//! humility: attached to dump
//! sequencer:
//! pin_sampler: index 6, timer at 574037 (in 485 ms), notifications 0x3f, last polled at 573537 (15 ms ago)
//! └─ async fn drv_psc_seq_server::pin_sampler::pin_sampler at drv/psc-seq-server/src/main.rs:720
//!    └─ select
//!       ├─ notification::wait(0x3f)
//!       └─ Timer until 574037 (in 485 ms)
//! psu_lifecycle[0]: index 0, last polled at 573537 (15 ms ago)
//! └─ async fn drv_psc_seq_server::psu_lifecycle::psu_lifecycle at drv/psc-seq-server/src/main.rs:741
//!    └─ async fn drv_psc_seq_server::wait_for_presence at drv/psc-seq-server/src/main.rs:988
//!       └─ async fn hubris_async::watch::{impl#1}::wait_for at lib/hubris-async/src/watch.rs:110
//!          └─ drv_psc_seq_server::PINS.changed()
//! ...
//! ```
//!
//! This works without any instrumentation in the firmware, by decoding each
//! async task's future using the compiler's debug info, in the style of
//! [lildb](https://cliffle.com/blog/lildb/). It relies on details of how
//! rustc lays out and describes `async fn` state machines, which aren't
//! stable, so it may need updating for new toolchains.
//!
//! If the Hubris task panicked or faulted while polling an async task, that
//! async task is marked "being polled", followed by the panic message or
//! fault. Its await tree then shows where it last suspended, which is where
//! it resumed from.
//!
//! Use `--locals` to also show the local variables saved at each `.await`.
//!
//! You can also give a name, to only show async tasks whose name (or whose
//! Hubris task's name) contains it.

use std::collections::HashMap;

use anyhow::{Result, anyhow, bail};
use clap::Parser;
use humility::core::Core;
use humility::hubris::*;
use humility_arch_arm::ARMRegister;
use humility_cli::{ExecutionContext, humility_cmd};
use humility_doppel::{FaultInfo, Task, TaskState};

/// The name of the static that `#[hubris_async::task]` declares to hold each
/// async task.
const STORAGE: &str = "__HUBRIS_ASYNC_TASK_STORAGE";

/// The name of the static that points to the header of the async task being
/// polled, if any.
const POLLING: &str = "HUBRIS_ASYNC_POLLING";

#[derive(Parser, Debug)]
#[clap(name = "async", about = env!("CARGO_PKG_DESCRIPTION"))]
pub struct AsyncArgs {
    /// show the local variables saved at each `.await`
    #[clap(long, short)]
    locals: bool,

    /// show values in decimal instead of hex
    #[clap(long, short)]
    decimal: bool,

    /// leave target halted
    #[clap(long)]
    leave_halted: bool,

    /// only show async tasks whose name, or whose Hubris task's name,
    /// contains this
    name: Option<String>,
}

/// A node in an await tree.
struct Node {
    label: String,
    children: Vec<Node>,
}

impl Node {
    fn leaf(label: String) -> Self {
        Self { label, children: vec![] }
    }

    fn print(&self, prefix: &str, last: bool) {
        let (branch, indent) =
            if last { ("└─ ", "   ") } else { ("├─ ", "│  ") };
        println!("{prefix}{branch}{}", self.label);
        let prefix = format!("{prefix}{indent}");
        for (i, child) in self.children.iter().enumerate() {
            child.print(&prefix, i + 1 == self.children.len());
        }
    }
}

/// Reads a little-endian integer of `size` bytes from `buf` at `offset`.
fn read_uint(buf: &[u8], offset: usize, size: usize) -> Result<u64> {
    let bytes = buf
        .get(offset..offset + size)
        .ok_or_else(|| anyhow!("read of {size} bytes at {offset} overruns"))?;
    Ok(bytes.iter().rev().fold(0, |acc, &b| (acc << 8) | b as u64))
}

/// Formats kernel time `t` relative to `now`.
fn when(t: u64, now: Option<u64>) -> String {
    match now {
        Some(now) if t >= now => format!("{t} (in {} ms)", t - now),
        Some(now) => format!("{t} ({} ms ago)", now - t),
        None => format!("{t}"),
    }
}

/// Splits the name of an `async fn` or block's state machine, e.g.
/// `foo::bar::{async_fn_env#0}<T>`, into the owning function's path
/// (`foo::bar`) and the rest (`{async_fn_env#0}<T>`). Generic arguments are
/// skipped, since they can contain other state machines' names.
fn split_env_name(name: &str) -> Option<(&str, &str)> {
    let mut depth = 0;
    for (i, c) in name.char_indices() {
        match c {
            '<' => depth += 1,
            '>' => depth -= 1,
            ':' if depth == 0 && name[i..].starts_with("::{async_") => {
                return Some((&name[..i], &name[i + 2..]));
            }
            _ => {}
        }
    }
    None
}

/// Whether `e` is the state machine of an `async fn` or `async` block.
fn is_async_env(e: &HubrisEnum) -> bool {
    e.name.starts_with("{async_") && e.name.contains("_env#")
}

struct Decoder<'a> {
    hubris: &'a HubrisArchive,
    core: &'a mut dyn Core,
    now: Option<u64>,
    args: &'a AsyncArgs,
    /// Memoized results of `contains_future`.
    contains_future: HashMap<HubrisGoff, bool>,
}

impl Decoder<'_> {
    fn size(&self, goff: HubrisGoff) -> Result<usize> {
        Ok(match self.hubris.lookup_type(goff)? {
            HubrisType::Base(b) => b.size,
            HubrisType::Struct(s) => s.size,
            HubrisType::Enum(e) => e.size,
            HubrisType::Union(u) => u.size,
            HubrisType::Array(a) => a.count * self.size(a.goff)?,
            HubrisType::Ptr(_) => 4,
        })
    }

    /// The fully qualified name of `goff`, without generic arguments.
    fn base_name(&self, goff: HubrisGoff) -> Option<String> {
        let name = self.hubris.type_full_name(goff)?;
        Some(name.split('<').next().unwrap_or(&name).to_string())
    }

    /// Skips over single-member wrapper structs, such as `Cell` and
    /// `UnsafeCell`, returning the offset and type of what they wrap.
    fn unwrap(
        &self,
        mut offset: usize,
        mut goff: HubrisGoff,
    ) -> (usize, HubrisGoff) {
        while let Ok(s) = self.hubris.lookup_struct(goff) {
            let [m] = s.members.as_slice() else { break };
            offset += m.offset;
            goff = m.goff;
        }
        (offset, goff)
    }

    /// Reads an integer member of the struct at `offset`, of type `goff`.
    fn read_member_uint(
        &self,
        buf: &[u8],
        offset: usize,
        goff: HubrisGoff,
        name: &str,
    ) -> Result<Option<u64>> {
        let s = self.hubris.lookup_struct(goff)?;
        let Ok(m) = s.lookup_member(name) else { return Ok(None) };
        let (o, g) = self.unwrap(offset + m.offset, m.goff);
        read_uint(buf, o, self.size(g)?).map(Some)
    }

    /// Reads an `Option<u64>` (possibly wrapped in a `Cell`) member of the
    /// struct at `offset`, of type `goff`. The outer `Option` is `None` if
    /// there's no such member.
    fn read_member_option(
        &self,
        buf: &[u8],
        offset: usize,
        goff: HubrisGoff,
        name: &str,
    ) -> Result<Option<Option<u64>>> {
        let s = self.hubris.lookup_struct(goff)?;
        let Ok(m) = s.lookup_member(name) else { return Ok(None) };
        let (o, g) = self.unwrap(offset + m.offset, m.goff);
        let e = self.hubris.lookup_enum(g)?;
        let v = e.determine_variant(self.hubris, &buf[o..])?;
        if v.name == "None" {
            return Ok(Some(None));
        }
        let vs = self.hubris.lookup_struct(
            v.goff.ok_or_else(|| anyhow!("Option variant has no type"))?,
        )?;
        let inner = vs.lookup_member("__0")?;
        let val = read_uint(buf, o + v.offset + inner.offset, 8)?;
        Ok(Some(Some(val)))
    }

    /// Whether a value of type `goff` contains a future we know how to
    /// describe: an `async fn` state machine, one of `hubris-async`'s leaf
    /// futures, or a `dyn Future` pointer.
    fn contains_future(&mut self, goff: HubrisGoff) -> bool {
        if let Some(&r) = self.contains_future.get(&goff) {
            return r;
        }
        // Assume not while we look, so recursive types terminate.
        self.contains_future.insert(goff, false);

        let members: Vec<HubrisGoff> = match self.hubris.lookup_type(goff) {
            Ok(HubrisType::Enum(e)) if is_async_env(e) => {
                self.contains_future.insert(goff, true);
                return true;
            }
            Ok(HubrisType::Enum(e)) => {
                e.variants.iter().filter_map(|v| v.goff).collect()
            }
            Ok(HubrisType::Struct(s)) => {
                if self.leaf_kind(goff).is_some() {
                    self.contains_future.insert(goff, true);
                    return true;
                }
                s.members.iter().map(|m| m.goff).collect()
            }
            Ok(HubrisType::Array(a)) => vec![a.goff],
            Ok(HubrisType::Ptr(p)) => match self.hubris.lookup_ptrtype(p) {
                Ok(g) => vec![g],
                Err(_) => vec![],
            },
            _ => vec![],
        };

        let r = members.into_iter().any(|g| self.contains_future(g));
        self.contains_future.insert(goff, r);
        r
    }

    fn leaf_kind(&self, goff: HubrisGoff) -> Option<&'static str> {
        match self.base_name(goff)?.as_str() {
            "hubris_async::time::Timer" => Some("Timer"),
            "hubris_async::notification::Notification" => Some("Notification"),
            "hubris_async::watch::Changed" => Some("Changed"),
            "hubris_async::select::Select" => Some("Select"),
            // A fat pointer, e.g. `&mut dyn core::future::future::Future`,
            // not the `dyn Future` it points to.
            n if n.starts_with('&')
                && n.ends_with("dyn core::future::future::Future") =>
            {
                Some("dyn Future")
            }
            _ => None,
        }
    }

    /// Returns the name of the variable at `addr`, if there is one.
    fn symbol(&self, addr: u64) -> Option<&str> {
        self.hubris
            .qualified_variables()
            .find(|(_, v)| u64::from(v.addr) == addr)
            .map(|(n, _)| n)
    }

    /// Formats the value of type `goff` at the start of `buf`.
    fn format(&self, buf: &[u8], goff: HubrisGoff) -> Result<String> {
        let fmt = HubrisPrintFormat {
            hex: !self.args.decimal,
            ..HubrisPrintFormat::default()
        };
        self.hubris.printfmt(buf, goff, fmt)
    }

    /// Describes the future of type `goff` at `offset` in `buf`.
    ///
    /// This is only called on values known to be futures from where they
    /// are (an async task, an `.await`, a `select` branch) or from their
    /// type, so it describes any type it doesn't recognize, rather than
    /// leaving it out.
    fn decode(
        &mut self,
        buf: &[u8],
        offset: usize,
        goff: HubrisGoff,
    ) -> Result<Node> {
        match self.hubris.lookup_type(goff)? {
            HubrisType::Enum(e) if is_async_env(e) => {
                self.decode_async(buf, offset, e)
            }
            HubrisType::Enum(e) => {
                let v = e.determine_variant(self.hubris, &buf[offset..])?;
                let label = format!(
                    "{}::{}",
                    self.base_name(goff).unwrap_or_else(|| e.name.clone()),
                    v.name
                );
                match v.goff {
                    Some(vg) => {
                        self.decode_opaque(buf, offset + v.offset, vg, label)
                    }
                    None => Ok(Node::leaf(label)),
                }
            }
            HubrisType::Struct(s) => match self.leaf_kind(goff) {
                Some("Timer") => {
                    let t =
                        self.read_member_uint(buf, offset, goff, "deadline")?;
                    let t =
                        t.ok_or_else(|| anyhow!("Timer has no deadline"))?;
                    Ok(Node::leaf(format!("Timer until {}", when(t, self.now))))
                }
                Some("Notification") => {
                    let m = self.read_member_uint(buf, offset, goff, "mask")?;
                    let m =
                        m.ok_or_else(|| anyhow!("Notification has no mask"))?;
                    Ok(Node::leaf(format!("notification::wait({m:#x})")))
                }
                Some("Changed") => {
                    let w =
                        self.read_member_uint(buf, offset, goff, "watch")?;
                    let w = w.ok_or_else(|| anyhow!("Changed has no watch"))?;
                    let what = match self.symbol(w) {
                        Some(name) => name.to_string(),
                        None => format!("Watch at {w:#x}"),
                    };
                    Ok(Node::leaf(format!("{what}.changed()")))
                }
                Some("dyn Future") => {
                    let p =
                        self.read_member_uint(buf, offset, goff, "pointer")?;
                    let v =
                        self.read_member_uint(buf, offset, goff, "vtable")?;
                    let label = match (p, v) {
                        (Some(p), Some(v)) => {
                            format!("dyn Future at {p:#x} (vtable {v:#x})")
                        }
                        _ => "dyn Future".to_string(),
                    };
                    Ok(Node::leaf(label))
                }
                Some("Select") => {
                    // `select` requires both branches to be futures.
                    let mut children = vec![];
                    for m in &s.members {
                        children.push(self.decode(
                            buf,
                            offset + m.offset,
                            m.goff,
                        )?);
                    }
                    Ok(Node { label: "select".to_string(), children })
                }
                _ => {
                    let label =
                        self.base_name(goff).unwrap_or_else(|| s.name.clone());
                    self.decode_opaque(buf, offset, goff, label)
                }
            },
            HubrisType::Array(a) => {
                let size = self.size(a.goff)?;
                let mut children = vec![];
                for i in 0..a.count {
                    children.push(self.decode(
                        buf,
                        offset + i * size,
                        a.goff,
                    )?);
                }
                Ok(Node { label: "array".to_string(), children })
            }
            HubrisType::Ptr(p) => {
                let addr = read_uint(buf, offset, 4)?;
                let target = self.hubris.lookup_ptrtype(p)?;
                let mut tbuf = vec![0; self.size(target)?];
                self.core.read_bulk(addr as u32, &mut tbuf)?;
                let mut node = self.decode(&tbuf, 0, target)?;
                node.label = format!("{} (at {addr:#x})", node.label);
                Ok(node)
            }
            _ => Ok(Node::leaf(
                self.base_name(goff).unwrap_or_else(|| format!("{goff}")),
            )),
        }
    }

    /// Describes a future we don't know how to interpret, the struct of type
    /// `goff` at `offset`, labelled `label`: the futures we recognize inside
    /// it, and with `--locals`, its other fields.
    fn decode_opaque(
        &mut self,
        buf: &[u8],
        offset: usize,
        goff: HubrisGoff,
        label: String,
    ) -> Result<Node> {
        let s = self.hubris.lookup_struct(goff)?;
        let mut fields = vec![];
        let mut futures = vec![];
        for m in &s.members {
            if self.contains_future(m.goff) {
                futures.push(self.decode(buf, offset + m.offset, m.goff)?);
            } else if self.args.locals {
                let val = self.format(&buf[offset + m.offset..], m.goff)?;
                fields.push(Node::leaf(format!("{} = {val}", m.name)));
            }
        }
        fields.extend(futures);
        Ok(Node { label, children: fields })
    }

    /// Describes the `async fn` (or block) state machine `e` at `offset`.
    fn decode_async(
        &mut self,
        buf: &[u8],
        offset: usize,
        e: &HubrisEnum,
    ) -> Result<Node> {
        let name = self
            .hubris
            .type_full_name(e.goff)
            .unwrap_or_else(|| e.name.clone());
        // The name is the owning function's path, then e.g.
        // `::{async_fn_env#0}`, then any generic arguments, which can
        // themselves name other async fns.
        let (owner, kind) = match split_env_name(&name) {
            Some((owner, kind)) => (owner, kind),
            None => ("?", name.as_str()),
        };
        let what = if kind.starts_with("{async_fn_env") {
            format!("async fn {owner}")
        } else {
            format!("async block in {owner}")
        };

        let v = e.determine_variant(self.hubris, &buf[offset..])?;
        let vg = v.goff.ok_or_else(|| anyhow!("{name} variant has no type"))?;
        let state = self.hubris.lookup_struct(vg)?;
        let base = offset + v.offset;

        if !state.name.starts_with("Suspend") {
            let status = match state.name.as_str() {
                "Unresumed" => "not started",
                "Returned" => "returned",
                "Panicked" => "panicked",
                other => other,
            };
            return Ok(Node::leaf(format!("{what} ({status})")));
        }

        let at = match v.member.and_then(|m| self.hubris.lookup_src(m)) {
            Some(src) => match &src.directory {
                Some(dir) if !dir.starts_with('/') => {
                    format!("{dir}/{}:{}", src.file, src.line)
                }
                _ => format!("{}:{}", src.file, src.line),
            },
            None => format!("await point {}", &state.name["Suspend".len()..]),
        };

        let mut children = vec![];
        if self.args.locals {
            // The debug info can list a variable more than once at the same
            // offset, e.g. an argument and the local it's moved into.
            let mut seen = vec![];
            for m in &state.members {
                if m.name.starts_with("__")
                    || seen.contains(&(&m.name, m.offset))
                {
                    continue;
                }
                seen.push((&m.name, m.offset));
                let val = self.format(&buf[base + m.offset..], m.goff)?;
                children.push(Node::leaf(format!("{} = {val}", m.name)));
            }
        }
        if let Ok(m) = state.lookup_member("__awaitee") {
            children.push(self.decode(buf, base + m.offset, m.goff)?);
        }

        Ok(Node { label: format!("{what} at {at}"), children })
    }
}

/// One async task's storage, as declared by `#[hubris_async::task]`.
struct Storage<'a> {
    /// The path of the task's `async fn`, e.g. `my_task::my_fn`.
    path: &'a str,
    variable: &'a HubrisVariable,
    module: &'a HubrisModule,
    buf: Vec<u8>,
}

/// The async task being polled in a Hubris task.
struct Polling {
    /// The address of the async task's header.
    header: u32,
    /// The panic message or fault that stopped the Hubris task, if any.
    fault: Option<String>,
}

/// Describes the fault that stopped Hubris task `t`, if it has faulted.
fn fault(
    hubris: &HubrisArchive,
    core: &mut dyn Core,
    tcbs: &[Task],
    t: HubrisTask,
) -> Result<Option<String>> {
    let HubrisTask::Task(i) = t else { return Ok(None) };
    let Some(TaskState::Faulted { fault, .. }) =
        tcbs.get(i as usize).map(|t| t.state)
    else {
        return Ok(None);
    };
    if fault != FaultInfo::Panic {
        return Ok(Some(format!("fault: {fault:?}")));
    }
    // The panic message is in the task's saved R4 (address) and R5
    // (length), as `humility tasks` reads it.
    let regs = hubris.registers(core, t)?;
    let (Some(&addr), Some(&len)) =
        (regs.get(&ARMRegister::R4), regs.get(&ARMRegister::R5))
    else {
        bail!("can't read panic message registers");
    };
    let mut buf = vec![0; len.min(255) as usize];
    core.read_bulk(addr, &mut buf)?;
    Ok(Some(String::from_utf8_lossy(&buf).into_owned()))
}

/// Prints the async tasks in `s`, and which is being polled, if any.
fn print_storage(
    d: &mut Decoder,
    s: &Storage,
    polling: Option<&Polling>,
) -> Result<()> {
    let hubris = d.hubris;
    let fn_name = s.path.rsplit("::").next().unwrap_or(s.path);
    let future_name = format!("{}::{fn_name}::{{async_fn_env#0}}", s.path);
    let future = hubris.lookup_enum_by_full_name(s.module, &future_name)?;

    // TaskPool { tasks: [TaskStorage { header, future }; POOL] }
    let pool = hubris.lookup_struct(s.variable.goff)?;
    let tasks = pool.lookup_member("tasks")?;
    let array = hubris.lookup_array(tasks.goff)?;
    let storage = hubris.lookup_struct(array.goff)?;
    let header = storage.lookup_member("header")?;
    let fut = storage.lookup_member("future")?;

    for i in 0..array.count {
        let base = tasks.offset + i * storage.size;
        let label = if array.count > 1 {
            format!("{fn_name}[{i}]")
        } else {
            fn_name.to_string()
        };

        let h = base + header.offset;
        let hg = header.goff;
        let spawned = d.read_member_uint(&s.buf, h, hg, "spawned")?;
        let poll_fn = d.read_member_uint(&s.buf, h, hg, "poll_fn")?;
        if spawned == Some(0) {
            println!("{label}: not spawned");
            continue;
        }
        if poll_fn == Some(0) {
            println!("{label}: completed");
            continue;
        }

        let mut status = vec![];
        let polled = polling.filter(|p| p.header == s.variable.addr + h as u32);
        if let Some(index) = d.read_member_uint(&s.buf, h, hg, "index")? {
            status.push(format!("index {index}"));
        }
        if d.read_member_uint(&s.buf, h, hg, "ready")? == Some(1) {
            status.push("ready".to_string());
        }
        if let Some(Some(t)) = d.read_member_option(&s.buf, h, hg, "wake_at")? {
            status.push(format!("timer at {}", when(t, d.now)));
        }
        match d.read_member_uint(&s.buf, h, hg, "notif_mask")? {
            Some(m) if m != 0 => status.push(format!("notifications {m:#x}")),
            _ => {}
        }
        match d.read_member_uint(&s.buf, h, hg, "notif_pending")? {
            Some(m) if m != 0 => status.push(format!("pending {m:#x}")),
            _ => {}
        }
        // For a task being polled, `last_poll` is when the poll that never
        // finished began, so say it's being polled instead.
        if polled.is_some() {
            status.push("being polled".to_string());
        } else if let Some(Some(t)) =
            d.read_member_option(&s.buf, h, hg, "last_poll")?
        {
            status.push(format!("last polled at {}", when(t, d.now)));
        }
        // Last, since a panic message can contain anything.
        if let Some(f) = polled.and_then(|p| p.fault.as_ref()) {
            status.push(f.clone());
        }
        println!("{label}: {}", status.join(", "));

        let node = match future {
            Some(e) => d.decode_async(&s.buf, base + fut.offset, e),
            None => Err(anyhow!("can't find future type {future_name}")),
        };
        match node {
            Ok(node) => node.print("", true),
            Err(e) => println!("└─ (can't decode: {e})"),
        }
    }

    Ok(())
}

fn asyncs(subargs: AsyncArgs, context: &mut ExecutionContext) -> Result<()> {
    let hubris = &context.cli.archive()?;

    let suffix = format!("::{STORAGE}");
    let mut storages = vec![];
    let mut pollings = vec![];
    for (name, variable) in hubris.qualified_variables() {
        if name == POLLING || name.ends_with(&format!("::{POLLING}")) {
            pollings.push(variable);
            continue;
        }
        let Some(path) = name.strip_suffix(&suffix) else { continue };
        let module = hubris.lookup_module(HubrisTask::from(variable.goff))?;
        if let Some(filter) = &subargs.name
            && !path.contains(filter.as_str())
            && !module.name.contains(filter.as_str())
        {
            continue;
        }
        storages.push(Storage {
            path,
            variable,
            module,
            buf: vec![0; variable.size],
        });
    }
    if storages.is_empty() {
        bail!("no hubris-async tasks found");
    }
    storages.sort_by_key(|s| (s.module.task, s.variable.addr));

    let mut core = context.cli.attach_live_or_dump_match(hubris)?;
    let core = &mut *core;

    core.halt()?;
    let result = (|| {
        let now = hubris.ticks(core).ok();
        for s in &mut storages {
            core.read_bulk(s.variable.addr, &mut s.buf)?;
        }
        let mut headers = vec![];
        for v in &pollings {
            let mut buf = [0; 4];
            core.read_bulk(v.addr, &mut buf)?;
            let header = u32::from_le_bytes(buf);
            if header != 0 {
                headers.push((HubrisTask::from(v.goff), header));
            }
        }
        let mut polling = HashMap::new();
        if !headers.is_empty() {
            let (base, count) = hubris.task_table(core)?;
            let task_t = hubris.lookup_struct_byname("Task")?;
            let tcbs =
                Task::load_tcbs(hubris, core, base, count as usize, task_t)?;
            for (t, header) in headers {
                let fault = fault(hubris, core, &tcbs, t)?;
                polling.insert(t, Polling { header, fault });
            }
        }

        let mut d = Decoder {
            hubris,
            core,
            now,
            args: &subargs,
            contains_future: HashMap::new(),
        };

        let mut module = None;
        for s in &storages {
            if module != Some(s.module.task) {
                if module.is_some() {
                    println!();
                }
                println!("{}:", s.module.name);
                module = Some(s.module.task);
            }
            print_storage(&mut d, s, polling.get(&s.module.task))?;
        }
        Ok(())
    })();

    if !subargs.leave_halted {
        core.run()?;
    }

    result
}

humility_cmd!(AsyncArgs, asyncs);
