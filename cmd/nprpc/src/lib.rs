// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! ## `humility nprpc`
//!
//! `humility nprpc` is an alias for [`humility temperance`], kept for backwards
//! compatibility. It takes the same arguments.
//!
//! [`humility temperance`]: #humility-temperance

use anyhow::Result;
use clap::Parser;
use humility_cli::{ExecutionContext, humility_cmd};

#[derive(Parser, Debug)]
#[clap(name = "nprpc", about = env!("CARGO_PKG_DESCRIPTION"))]
pub struct NprpcArgs {
    #[clap(flatten)]
    temperance: cmd_temperance::Args,
}

fn nprpccmd(args: NprpcArgs, context: &mut ExecutionContext) -> Result<()> {
    cmd_temperance::Args::run(args.temperance, context)
}

humility_cmd!(NprpcArgs, nprpccmd);
