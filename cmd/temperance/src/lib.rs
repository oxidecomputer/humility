// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! ## `humility temperance`
//!
//! `humility temperance` works with the `temperance` interfaces that tasks expose with
//! `temperance_net::expose_interface!`. The schemas are read from a debug-only
//! INFO section of the archive.
//!
//! Archives from before Hubris switched to `temperance` expose `nprpc`
//! interfaces instead, which speak wire version 1. These are listed and called
//! the same way; the `WIRE` column of `list` shows each interface's wire
//! version.
//!
//! `humility temperance list` lists methods and types from exposed interfaces.
//!
//! ```console
//! $ humility -a build-gimlet-f-dev-image-default.zip temperance list
//! TASK         INTERFACE    WIRE KEY              METHOD
//! sbirpc       all_rpcs     2    c2e0f61c244390d6 sp3_sb_tsi/read_cpu_temp
//!                                                 rqst: ()
//!                                                 resp: enum Result { Ok(f32), Err(u32) }
//! ...
//!
//! TYPES (sbirpc/all_rpcs)
//!     enum SbRmiCallError { I2cError { code: u32 }, Timeout, ... }
//!     ...
//! ```
//!
//! `humility temperance call` calls a method over the network. This uses the
//! schema information from the archive to convert the JSON `--arg` into a
//! request, and the response back into JSON. Use `--ip` on the top
//! level to specify the address of the device. Providing `--task` will
//! automatically select the correct port, or a specific port can be provided
//! using `--port`.
//!
//! ```console
//! $ humility \
//!     -a build-gimlet-f-dev-image-default.zip \
//!     --ip 'fe80::c1d:7dff:feef:9f1d%eth0' \
//!     temperance call --task 'sbirpc' sp3_sb_rmi/read_cclk_freq_limit
//! {
//!   "Ok": 3700
//! }
//! ```
//!
//! `--arg` defaults to `null`, which is suitable for methods that take `()`.
//! Enums use serde's default JSON representation, e.g. `"Timeout"` or
//! `{"I2cError": {"code": 3}}`.
//!
//! Use `-t` to select the interfaces of a specific task.

use std::collections::BTreeSet;
use std::net::{SocketAddr, SocketAddrV6};
use std::time::Duration;

use anyhow::{Context, Result, anyhow, bail};
use clap::{Parser, Subcommand};
use humility::hubris::{HubrisArchive, HubrisModule};
use humility_cli::{ExecutionContext, humility_cmd};
use humility_doppel::nprpc_schema;
use humility_net::ScopedV6Addr;
use postcard_schema::key::Key;
use postcard_schema::schema::OwnedDataModelType;
use temperance::flat::{
    OwnedFlatInterface, OwnedInterfaceInfo, OwnedMethodInfo,
};
use temperance::io::client::Backend;
use temperance::wire::{HEADER_LEN, WireVersion};
use temperance::{ClientError, ClientIoError};
use temperance_udp::{MAX_UDP_PAYLOAD, UdpClient, VecStorage};

#[derive(Parser, Debug)]
#[clap(name = "temperance", about = env!("CARGO_PKG_DESCRIPTION"))]
pub struct TemperanceArgs {
    /// only use interfaces exposed by this task
    #[clap(long, short, global = true)]
    task: Option<String>,

    #[clap(subcommand)]
    cmd: TemperanceCmd,
}

#[derive(Subcommand, Debug)]
enum TemperanceCmd {
    /// list all methods, with their request and response types
    List,
    /// call a method over the network
    Call {
        /// full name of the method to call, e.g. `iface/method`
        call: String,

        /// the server's socket, e.g. `5501`
        #[clap(long)]
        port: Option<u16>,

        /// request body, as JSON. Can be omitted for methods that take `()` as
        /// an argument.
        #[clap(long, default_value = "null")]
        arg: String,

        /// how long to wait for the response, in milliseconds
        #[clap(long, default_value = "1000")]
        timeout_ms: u64,
    },
}

fn temperancecmd(
    subargs: TemperanceArgs,
    context: &mut ExecutionContext,
) -> Result<()> {
    let hubris = context.cli.archive()?;
    let ifaces = load(&hubris, subargs.task.as_deref())?;

    match subargs.cmd {
        TemperanceCmd::List => {
            list(&ifaces);
            Ok(())
        }
        TemperanceCmd::Call { port, call, arg, timeout_ms } => {
            // Get IP addr from `humility --ip`
            let Some(ip_res) = context.cli.ip.as_ref().cloned() else {
                bail!("missing target IP, specify with `--ip`");
            };
            let ScopedV6Addr { ip, scopeid } = ip_res
                .0
                .context("failed to parse IP address for temperance")?;

            let get_socket = |t: &str| -> Result<u16> {
                Ok(hubris
                    .manifest
                    .get_socket_by_task(t)
                    .with_context(|| {
                        format!("failed to get socket for task {t}")
                    })?
                    .port)
            };

            // Get port from `humility temperance call --port`, OR if `--task`
            // is provided, then use that instead.
            let port = match (port, subargs.task) {
                // If ONLY `port` is provided, use that.
                (Some(p), None) => p,
                // If ONLY `task` is provided, attempt to use that.
                (None, Some(t)) => get_socket(&t)?,
                // if BOTH `task` AND `port` are provided, make sure they match.
                (Some(p), Some(t)) => {
                    let tp = get_socket(&t)?;
                    if p != tp {
                        bail!(
                            "`--task` detected {tp} \
                            but `--port` specified {p}, refusing to continue"
                        );
                    }
                    p
                }
                (None, None) => bail!("must provide `--port` or `--task`!"),
            };
            let target = SocketAddrV6::new(ip, port, 0, scopeid).into();

            let (iface, method) = find_method(&ifaces, &call)?;
            let arg = serde_json::from_str(&arg)
                .with_context(|| format!("parsing --arg as JSON: {arg}"))?;
            let resp = call_method(iface, method, &arg, target, timeout_ms)?;
            println!("{}", serde_json::to_string_pretty(&resp)?);
            Ok(())
        }
    }
}

/// Loads exposed interfaces (all interfaces in the archive, or filtered to a
/// specific task).
fn load(
    hubris: &HubrisArchive,
    task: Option<&str>,
) -> Result<Vec<(String, OwnedInterfaceInfo)>> {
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
        for iface in load_interfaces(hubris, module)? {
            ifaces.push((module.name.clone(), iface));
        }
    }

    if ifaces.is_empty() {
        match task {
            Some(task) => bail!("task {task} does not expose any interfaces"),
            None => bail!("no tasks expose any temperance interfaces"),
        }
    }

    Ok(ifaces)
}

/// Loads the interfaces a module exposes.
///
/// Supports v1 `nprpc` interfaces as well as v2 `temperance` interfaces.
fn load_interfaces(
    hubris: &HubrisArchive,
    module: &HubrisModule,
) -> Result<Vec<OwnedInterfaceInfo>> {
    let mut ifaces = vec![];

    for schema in &module.temperance_schemas {
        let iface =
            postcard2::from_bytes::<OwnedFlatInterface>(&schema.contents)
                .map_err(anyhow::Error::new)
                .and_then(|flat| Ok(flat.decode()?))
                .with_context(|| {
                    format!("{}: decoding {}", module.name, schema.name)
                })?;
        ifaces.push(iface);
    }

    // Convert all `.nprpc_schema` sections into `temperance` interfaces
    for iface in nprpc_schema::load_interfaces(hubris, module)? {
        let ty = |t| {
            postcard_schema_legacy::ng_v0_4::convert(t)
                .map_err(|e| anyhow!("converting schema {t}: {e}"))
        };
        let methods = iface
            .methods
            .iter()
            .map(|m| {
                Ok(OwnedMethodInfo {
                    name: m.name.clone(),
                    key: Key::from_bytes(m.key.to_bytes()),
                    rqst_schema: ty(&m.req_schema)?,
                    resp_schema: ty(&m.resp_schema)?,
                })
            })
            .collect::<Result<_>>()?;

        let interface = OwnedInterfaceInfo {
            name: iface.name.clone(),
            wire_version: WireVersion::V1,
            max_request_size: iface.max_request_size,
            max_response_size: iface.max_response_size,
            methods,
        };

        ifaces.push(interface);
    }

    Ok(ifaces)
}

fn list(ifaces: &[(String, OwnedInterfaceInfo)]) {
    println!(
        "{:12} {:12} {:4} {:16} METHOD",
        "TASK", "INTERFACE", "WIRE", "KEY"
    );
    for (task, iface) in ifaces {
        let wire = iface.wire_version.to_u8();
        for m in &iface.methods {
            let key = u64::from_le_bytes(m.key.to_bytes());
            println!(
                "{task:12} {:12} {wire:<4} {key:016x} {}",
                iface.name, m.name
            );
            println!("{:47} rqst: {}", "", m.rqst_schema);
            println!("{:47} resp: {}", "", m.resp_schema);
        }
    }

    for (task, iface) in ifaces {
        let defs = iface
            .methods
            .iter()
            .flat_map(|m| [&m.rqst_schema, &m.resp_schema])
            .flat_map(|ty| ty.all_used_types())
            .filter(|ty| match ty {
                OwnedDataModelType::Struct { .. } => true,
                // Skip top level `Option` and `Result` as unique types, they
                // are shown in the method listing, and non-primitve T/E types
                // are also listed as used types. `postcard-schema-ng`'s impls
                // of `Schema` for these types use the names `Result<T, E>` and
                // `Option<T>` specifically. This avoids a bunch of repetition
                // such as:
                //
                // ```
                // TYPES (sbirpc/all_rpcs)
                //   enum Result<T, E> { Ok(()), Err(u32) }
                //   enum Result<T, E> { Ok(f32), Err(u32) }
                //   enum Result<T, E> { Ok(u32), Err(SbRmiCallError) }
                //   enum Result<T, E> { Ok(u8), Err(u32) }
                //   enum SbRmiCallError { ... }
                // ```
                //
                // postcard-schema 1.0 uses `Result` instead of Result<T, E>.
                OwnedDataModelType::Enum { name, .. } => {
                    !matches!(&**name, "Option<T>" | "Result<T, E>" | "Result")
                }
                _ => false,
            })
            .map(|ty| ty.to_pseudocode())
            .collect::<BTreeSet<_>>();

        if !defs.is_empty() {
            println!("\nTYPES ({task}/{})", iface.name);
            for def in defs {
                println!("    {def}");
            }
        }
    }
}

/// Finds a method by its full name.
///
/// A common method may be exposed by more than one task or interface. Dupes are
/// allowed as long as the name+keys of all instances match.
fn find_method<'a>(
    ifaces: &'a [(String, OwnedInterfaceInfo)],
    name: &str,
) -> Result<(&'a OwnedInterfaceInfo, &'a OwnedMethodInfo)> {
    let found = ifaces
        .iter()
        .flat_map(|(task, iface)| {
            iface.methods.iter().map(move |m| (task, iface, m))
        })
        .filter(|(_, _, m)| m.name == name)
        .collect::<Vec<_>>();

    match found.as_slice() {
        [] => bail!("no method named {name}, see `humility temperance list`"),
        [(first, iface, m), rest @ ..] => {
            // Keys differ between wire versions, so this also catches a method
            // exposed with two versions.
            if let Some((task, _, _)) =
                rest.iter().find(|(_, _, o)| o.key != m.key)
            {
                bail!(
                    "{name} differs between tasks {first} and {task}, use -t \
                     to select a specific task's method",
                );
            }
            Ok((iface, m))
        }
    }
}

/// Calls `method` on the server at `target`, returning the response as JSON.
fn call_method(
    iface: &OwnedInterfaceInfo,
    method: &OwnedMethodInfo,
    arg: &serde_json::Value,
    target: SocketAddr,
    timeout_ms: u64,
) -> Result<serde_json::Value> {
    let version = iface.wire_version;
    let body = postcard_dyn::to_stdvec_dyn(&method.rqst_schema, arg)
        .with_context(|| {
            format!(
                "--arg doesn't match the request schema {}",
                method.rqst_schema
            )
        })?;

    let mut client = connect(target, timeout_ms, body.len())?;
    let resp = client
        .send_then_receive_raw_versioned(version, method.key, &body)
        .map_err(|e| {
            let context = match &e {
                ClientIoError::Io(io) if temperance_udp::is_timeout(io) => {
                    format!("no response from {target} within {timeout_ms}ms")
                }
                ClientIoError::Io(_) => format!("calling {target}"),
                ClientIoError::Client(ClientError::Server(_)) => {
                    "server rejected the request".to_string()
                }
                ClientIoError::Client(ClientError::ServerVersionMismatch(
                    theirs,
                )) => format!(
                    "the server speaks wire version {}, but the archive's \
                     {} interface uses version {}; is the archive for the \
                     image the target is running?",
                    theirs.to_u8(),
                    iface.name,
                    version.to_u8(),
                ),
                _ => format!("calling {}", method.name),
            };
            anyhow::Error::new(e).context(context)
        })?;

    postcard_dyn::from_slice_dyn(&method.resp_schema, resp.body).with_context(
        || {
            format!(
                "response doesn't match the response schema {}",
                method.resp_schema
            )
        },
    )
}

/// Connects to the server at `target`, with room for a request body of
/// `rqst_len` bytes.
fn connect(
    target: SocketAddr,
    timeout_ms: u64,
    rqst_len: usize,
) -> Result<UdpClient<VecStorage>> {
    let storage = VecStorage::new(HEADER_LEN + rqst_len, MAX_UDP_PAYLOAD);
    let client = UdpClient::connect(target, storage)
        .with_context(|| format!("connecting to {target}"))?;
    client
        .set_timeout(Some(Duration::from_millis(timeout_ms)))
        .context("setting read timeout")?;
    Ok(client)
}

humility_cmd!(TemperanceArgs, temperancecmd);
