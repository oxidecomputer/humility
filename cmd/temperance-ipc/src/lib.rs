// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! ## `humility temperance-ipc`
//!
//! robo: `humility temperance-ipc` works with the `temperance` interfaces that
//! tasks serve over Hubris IPC and expose with
//! `temperance_ipc::expose_interface!`. The schemas are read from a debug-only
//! `.temperance_ipc_schema` section of the archive, and calls go through
//! hiffy, the same way `humility hiffy` calls idol interfaces.
//!
//! robo: `humility temperance-ipc list` lists the exposed methods and the types
//! they use:
//!
//! ```console
//! $ humility temperance-ipc list
//! TASK         INTERFACE    WIRE KEY              METHOD
//! user_leds    user_leds_rpc 2    ebf5aeaf07361059 user_leds_rpc/led_on
//!                                                 rqst: u32
//!                                                 resp: enum Result { Ok(()), Err(LedError) }
//! ...
//! ```
//!
//! robo: `humility temperance-ipc call` calls a method, with its argument
//! given as JSON in `--arg` and the response printed as JSON:
//!
//! ```console
//! $ humility temperance-ipc call user_leds_rpc/led_on --arg 0
//! {
//!   "Ok": null
//! }
//! ```
//!
//! robo: If more than one task exposes a method with the same name, select
//! one with `--task`.

use std::collections::BTreeSet;
use std::time::Duration;

use anyhow::{Context, Result, anyhow, bail};
use clap::{Parser, Subcommand};
use hif::{Op, TargetFunction};
use humility::hubris::{HubrisArchive, HubrisModule, HubrisTask};
use humility_cli::{ExecutionContext, humility_cmd};
use humility_hiffy::HiffyContext;
use humility_idol::IpcError;
use postcard_schema::Schema;
use postcard_schema::schema::OwnedDataModelType;
use temperance::flat::{
    OwnedFlatInterface, OwnedInterfaceInfo, OwnedMethodInfo,
};
use temperance::wire::{HEADER_LEN, Header, Operation, WireError};

// TODO(robo): These mirror `lib/temperance-ipc` in Hubris; keep them in sync.
const OP_BASE: u32 = 0x7E00;
const FLAG_RQST_LEASED: u32 = 1 << 0;
const REPLY_SERVER_FAILED: u32 = 1;

// TODO(robo): 28 is a guess at hiffy's `Send` payload limit; confirm it.
const MAX_INLINE_FRAME: usize = 28;

const SEQNO: u16 = 0x7E57;

#[derive(Parser, Debug)]
#[clap(name = "temperance-ipc", about = env!("CARGO_PKG_DESCRIPTION"))]
pub struct TemperanceIpcArgs {
    /// robo: only use interfaces exposed by this task
    #[clap(long, short, global = true)]
    task: Option<String>,

    #[clap(subcommand)]
    cmd: TemperanceIpcCmd,
}

#[derive(Subcommand, Debug)]
enum TemperanceIpcCmd {
    /// robo: list the exposed interfaces, their methods and types
    List,
    /// robo: call a method via hiffy
    Call {
        /// robo: the method to call, e.g. `user_leds_rpc/led_on`
        call: String,

        /// robo: the method's argument, as JSON
        #[clap(long, default_value = "null")]
        arg: String,

        /// robo: hiffy timeout
        #[clap(
            long, short = 'T', default_value_t = 5000,
            value_name = "timeout_ms", value_parser = parse_int::parse::<u64>
        )]
        timeout: u64,
    },
}

/// robo: An interface, and the task that serves it.
struct Exposed {
    task_name: String,
    task: HubrisTask,
    iface: OwnedInterfaceInfo,
}

fn temperance_ipc(
    subargs: TemperanceIpcArgs,
    context: &mut ExecutionContext,
) -> Result<()> {
    let hubris = &context.cli.archive()?;
    let ifaces = load(hubris, subargs.task.as_deref())?;

    match subargs.cmd {
        TemperanceIpcCmd::List => {
            list(&ifaces);
            Ok(())
        }
        TemperanceIpcCmd::Call { call, arg, timeout } => {
            let (exposed, method) = find_method(&ifaces, &call)?;
            let arg: serde_json::Value = serde_json::from_str(&arg)
                .with_context(|| format!("parsing --arg as JSON: {arg}"))?;

            let log = context.log();
            let core = &mut *context.cli.attach_live_booted(hubris)?;
            let timeout = Duration::from_millis(timeout);
            let mut hiffy = HiffyContext::new(hubris, core, timeout, log)?;

            let resp = call_method(&mut hiffy, core, exposed, method, &arg)?;
            println!("{}", serde_json::to_string_pretty(&resp)?);
            Ok(())
        }
    }
}

fn load(hubris: &HubrisArchive, task: Option<&str>) -> Result<Vec<Exposed>> {
    let modules = match task {
        Some(name) => {
            let task = hubris
                .lookup_task(name)
                .ok_or_else(|| anyhow!("unknown task {name}"))?;
            vec![hubris.lookup_module(task)?]
        }
        None => hubris.modules().collect(),
    };

    let mut ifaces = vec![];
    for module in modules {
        for iface in load_interfaces(module)? {
            ifaces.push(Exposed {
                task_name: module.name.clone(),
                task: module.task,
                iface,
            });
        }
    }

    if ifaces.is_empty() {
        match task {
            Some(task) => {
                bail!(
                    "task {task} does not expose any temperance-ipc interfaces"
                )
            }
            None => bail!("no tasks expose any temperance-ipc interfaces"),
        }
    }

    Ok(ifaces)
}

/// robo: Decodes the interfaces in a module's `.temperance_ipc_schema`
/// section.
// TODO(robo): Same as `load_interfaces` in `humility temperance`, minus the
// nprpc fallback; share it?
fn load_interfaces(module: &HubrisModule) -> Result<Vec<OwnedInterfaceInfo>> {
    module
        .temperance_ipc_schemas
        .iter()
        .map(|schema| {
            postcard2::from_bytes::<OwnedFlatInterface>(&schema.contents)
                .map_err(anyhow::Error::new)
                .and_then(|flat| Ok(flat.decode()?))
                .with_context(|| {
                    format!("{}: decoding {}", module.name, schema.name)
                })
        })
        .collect()
}

// TODO(robo): Copied from `humility temperance list`; share it?
fn list(ifaces: &[Exposed]) {
    println!(
        "{:12} {:12} {:4} {:16} METHOD",
        "TASK", "INTERFACE", "WIRE", "KEY"
    );
    for Exposed { task_name, iface, .. } in ifaces {
        let wire = iface.wire_version.to_u8();
        for m in &iface.methods {
            let key = u64::from_le_bytes(m.key.to_bytes());
            println!(
                "{task_name:12} {:12} {wire:<4} {key:016x} {}",
                iface.name, m.name
            );
            println!("{:47} rqst: {}", "", m.req_schema);
            println!("{:47} resp: {}", "", m.resp_schema);
        }
    }

    for Exposed { task_name, iface, .. } in ifaces {
        let defs = iface
            .methods
            .iter()
            .flat_map(|m| [&m.req_schema, &m.resp_schema])
            .flat_map(|ty| ty.all_used_types())
            .filter(|ty| match ty {
                OwnedDataModelType::Struct { .. } => true,
                // robo: Skip `Option` and `Result`, as `humility temperance
                // list` does.
                OwnedDataModelType::Enum { name, .. } => {
                    !matches!(&**name, "Option<T>" | "Result<T, E>" | "Result")
                }
                _ => false,
            })
            .map(|ty| ty.to_pseudocode())
            .collect::<BTreeSet<_>>();

        if !defs.is_empty() {
            println!("\nTYPES ({task_name}/{})", iface.name);
            for def in defs {
                println!("    {def}");
            }
        }
    }
}

/// robo: Finds a method by its full name.
///
/// robo: Unlike `humility temperance`, duplicates must also be served by the
/// same task, since the call goes to that task rather than to a port.
fn find_method<'a>(
    ifaces: &'a [Exposed],
    name: &str,
) -> Result<(&'a Exposed, &'a OwnedMethodInfo)> {
    let found = ifaces
        .iter()
        .flat_map(|e| e.iface.methods.iter().map(move |m| (e, m)))
        .filter(|(_, m)| m.name == name)
        .collect::<Vec<_>>();

    match found.as_slice() {
        [] => {
            bail!("no method named {name}, see `humility temperance-ipc list`")
        }
        [(first, m), rest @ ..] => {
            if let Some((other, _)) = rest
                .iter()
                .find(|(e, o)| o.key != m.key || e.task != first.task)
            {
                bail!(
                    "{name} is exposed by tasks {} and {}, use -t to select \
                     one",
                    first.task_name,
                    other.task_name,
                );
            }
            Ok((first, m))
        }
    }
}

/// robo: The largest response frame `method` can produce: a header, and either
/// its response or a `WireError`. Unbounded responses get all of hiffy's
/// return stack.
fn max_resp_frame(method: &OwnedMethodInfo, hiffy: &HiffyContext) -> usize {
    let err = <WireError as Schema>::SCHEMA.max_size().unwrap_or(1);
    match method.resp_schema.max_size() {
        Some(n) => HEADER_LEN + n.max(err),
        None => hiffy.rstack_size(),
    }
}

fn call_method(
    hiffy: &mut HiffyContext,
    core: &mut dyn humility::core::Core,
    exposed: &Exposed,
    method: &OwnedMethodInfo,
    arg: &serde_json::Value,
) -> Result<serde_json::Value> {
    let HubrisTask::Task(task_id) = exposed.task else {
        bail!("interface is exposed by the kernel?");
    };

    let frame = encode_request(&exposed.iface, method, arg)?;

    let nreply = max_resp_frame(method, hiffy);
    if nreply > hiffy.rstack_size() {
        bail!(
            "response of up to {nreply} bytes won't fit in hiffy's {} byte \
             return stack",
            hiffy.rstack_size()
        );
    }

    // TODO(robo): A server built without the `leases` feature faults hiffy
    // on a leased request, and the schema doesn't say which servers have it.
    let leased = frame.len() > MAX_INLINE_FRAME;
    let func = if leased {
        let data_size = hiffy
            .data_size()
            .map_err(|_| anyhow!("hiffy has no data area for leases"))?;
        if frame.len() > data_size {
            bail!(
                "request of {} bytes won't fit in hiffy's {data_size} byte \
                 data area",
                frame.len()
            );
        }
        hiffy.get_function("SendLeaseRead", 5)?
    } else {
        hiffy.get_function("Send", 4)?
    };
    let ops = request_ops(task_id, &frame, nreply, func.id, leased);
    let data = leased.then_some(frame.as_slice());

    let mut results = hiffy.run(core, &ops, data)?;
    let reply = match results.pop() {
        Some(Ok(reply)) => reply,
        Some(Err(IpcError::ServerDied(_))) => {
            bail!("the server task died or restarted during the call")
        }
        Some(Err(IpcError::Error(REPLY_SERVER_FAILED))) => {
            bail!("the server failed to produce a reply")
        }
        Some(Err(e)) => bail!("call failed: {e:?}"),
        None => bail!("hiffy returned no results"),
    };

    decode_reply(method, &reply)
}

/// robo: Encodes a request frame for `method`, refusing a body larger than the
/// request schema allows, since the server would reply-fault hiffy.
fn encode_request(
    iface: &OwnedInterfaceInfo,
    method: &OwnedMethodInfo,
    arg: &serde_json::Value,
) -> Result<Vec<u8>> {
    let body = postcard_dyn::to_stdvec_dyn(&method.req_schema, arg)
        .with_context(|| {
            format!(
                "--arg doesn't match the request schema {}",
                method.req_schema
            )
        })?;

    if let Some(max) = method.req_schema.max_size()
        && body.len() > max
    {
        bail!(
            "request body is {} bytes, but {} accepts at most {max}",
            body.len(),
            method.name
        );
    }

    let mut frame = vec![0u8; HEADER_LEN];
    Header {
        version: iface.wire_version,
        op: Operation::Request,
        seqno: SEQNO,
        key: method.key,
    }
    .write_to(&mut frame)
    .map_err(|e| anyhow!("writing header: {e:?}"))?;
    frame.extend_from_slice(&body);
    Ok(frame)
}

/// robo: Builds the HIF program for one call. Arguments are pushed in the
/// order hiffy's `Send` and `SendLeaseRead` take them (see
/// `task/hiffy/src/common.rs` in Hubris).
fn request_ops(
    task_id: u32,
    frame: &[u8],
    nreply: usize,
    func: TargetFunction,
    leased: bool,
) -> Vec<Op> {
    let push = |val: u32| {
        if val <= u8::MAX as u32 {
            Op::Push(val as u8)
        } else if val <= u16::MAX as u32 {
            Op::Push16(val as u16)
        } else {
            Op::Push32(val)
        }
    };

    let mut ops = vec![push(task_id)];
    if leased {
        ops.push(push(OP_BASE | FLAG_RQST_LEASED));
        ops.push(push(0));
        ops.push(push(nreply as u32));
        ops.push(push(frame.len() as u32));
        ops.push(Op::Call(func));
        ops.push(Op::DropN(5));
    } else {
        ops.push(push(OP_BASE));
        ops.extend(frame.iter().map(|b| Op::Push(*b)));
        ops.push(push(frame.len() as u32));
        ops.push(push(nreply as u32));
        ops.push(Op::Call(func));
        ops.push(Op::DropN((4 + frame.len()) as u8));
    }
    ops.push(Op::Done);
    ops
}

/// robo: Decodes a response frame. hiffy may return the reply with trailing
/// bytes, which the response body's decoding ignores.
fn decode_reply(
    method: &OwnedMethodInfo,
    reply: &[u8],
) -> Result<serde_json::Value> {
    let (hedr, body) = Header::read_from_any(reply)
        .map_err(|e| anyhow!("bad response header: {e:?}"))?;
    if hedr.seqno != SEQNO {
        bail!("response has seqno {:#x}, expected {SEQNO:#x}", hedr.seqno);
    }
    match hedr.op {
        Operation::Response if hedr.key == method.key => {
            postcard_dyn::from_slice_dyn(&method.resp_schema, body)
                .with_context(|| {
                    format!(
                        "response doesn't match the response schema {}",
                        method.resp_schema
                    )
                })
        }
        Operation::Response => bail!("response has the wrong key"),
        Operation::ErrorResponse => match body.first() {
            Some(&code) => {
                bail!("server rejected the request: {}", WireError(code))
            }
            None => bail!("server rejected the request, without a reason"),
        },
        op => bail!("unexpected operation in response: {op:?}"),
    }
}

humility_cmd!(TemperanceIpcArgs, temperance_ipc);

#[cfg(test)]
mod tests {
    use super::*;
    use postcard_schema::key::Key;
    use postcard_schema::max_len::MaxLenByteSlice;
    use temperance::wire::WireVersion;

    fn iface() -> OwnedInterfaceInfo {
        OwnedInterfaceInfo {
            name: "demo".to_string(),
            wire_version: WireVersion::CURRENT,
            max_request_size: None,
            max_response_size: None,
            methods: vec![],
        }
    }

    fn method() -> OwnedMethodInfo {
        OwnedMethodInfo {
            name: "demo/bump".to_string(),
            key: Key::from_bytes([1, 2, 3, 4, 5, 6, 7, 8]),
            req_schema: OwnedDataModelType::from(<u32 as Schema>::SCHEMA),
            resp_schema: OwnedDataModelType::from(<u64 as Schema>::SCHEMA),
        }
    }

    fn reply(op: Operation, body: &[u8], pad: usize) -> Vec<u8> {
        let mut buf = vec![0u8; HEADER_LEN];
        Header {
            version: WireVersion::CURRENT,
            op,
            seqno: SEQNO,
            key: method().key,
        }
        .write_to(&mut buf)
        .unwrap();
        buf.extend_from_slice(body);
        buf.extend(std::iter::repeat_n(0, pad));
        buf
    }

    #[test]
    fn inline_request() {
        let frame =
            encode_request(&iface(), &method(), &serde_json::json!(300))
                .unwrap();
        assert_eq!(frame.len(), HEADER_LEN + 2);
        assert_eq!(frame[0], WireVersion::CURRENT.to_u8());
        assert_eq!(frame[HEADER_LEN..], [0xAC, 0x02]);

        let ops = request_ops(9, &frame, 22, TargetFunction(3), false);
        let mut expected = vec![Op::Push(9), Op::Push16(OP_BASE as u16)];
        expected.extend(frame.iter().map(|b| Op::Push(*b)));
        expected.extend([
            Op::Push(frame.len() as u8),
            Op::Push(22),
            Op::Call(TargetFunction(3)),
            Op::DropN(4 + frame.len() as u8),
            Op::Done,
        ]);
        assert_eq!(ops, expected);
    }

    #[test]
    fn leased_request() {
        let frame = vec![0u8; 400];
        let ops = request_ops(9, &frame, 22, TargetFunction(4), true);
        assert_eq!(
            ops,
            [
                Op::Push(9),
                Op::Push16((OP_BASE | FLAG_RQST_LEASED) as u16),
                Op::Push(0),
                Op::Push(22),
                Op::Push16(400),
                Op::Call(TargetFunction(4)),
                Op::DropN(5),
                Op::Done,
            ]
        );
    }

    #[test]
    fn oversized_request() {
        let m = OwnedMethodInfo {
            req_schema: OwnedDataModelType::from(
                <MaxLenByteSlice<'_, 4> as Schema>::SCHEMA,
            ),
            ..method()
        };
        let ok = serde_json::json!([1, 2, 3, 4]);
        assert!(encode_request(&iface(), &m, &ok).is_ok());
        let big = serde_json::json!([1, 2, 3, 4, 5]);
        assert!(encode_request(&iface(), &m, &big).is_err());
    }

    #[test]
    fn padded_response() {
        let r = reply(Operation::Response, &[42], 9);
        assert_eq!(decode_reply(&method(), &r).unwrap(), serde_json::json!(42));
    }

    #[test]
    fn error_response() {
        let r = reply(Operation::ErrorResponse, &[13], 9);
        let err = decode_reply(&method(), &r).unwrap_err().to_string();
        assert!(err.contains("unknown method"), "{err}");
    }
}
