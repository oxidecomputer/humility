// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at https://mozilla.org/MPL/2.0/.

//! Mirror (doppelganger) versions of types from Hubris.
//!
//! We do this instead of directly including the Hubris abi crate, say, because
//! we have to support many versions of Hubris. Defining our own types lets us
//! be more flexible, take advantage of `std`, and use host-size values for
//! things like `usize` if we want.
//!
//! Is this duplicative? Yes! It sure is. However, if we didn't have these
//! types, this same information would be _spread throughout the debugger
//! codebase_, which is both duplicative and fragile.
//!
//! Also note that doing things this way means the layout and in-memory
//! representation of these types is totally independent from those used in
//! Hubris. For instance, enums can be freely reordered.
//!
//! This module is intended to be imported and used by name in the event of
//! conflicts, e.g. `doppel::TaskId`, so the types herein don't have prefixes on
//! their names.
//!
//! # Compatibility
//!
//! Compatibility between these types and the types used in the Hubris
//! application is maintained through the `Load` impls. Generally speaking,
//!
//! - enums here can be any _superset_ of the ones in the application,
//! - struct fields can be any _subset._
//!
//! That is, we can add enum cases the application doesn't understand without
//! breaking compatibility, and the application can have struct fields we don't
//! interpret.

use anyhow::{Context, Result, anyhow, bail};
use humility::reflect::{self, Base, Load, Ptr, Value};
use indexmap::IndexMap;
use std::fmt;
use std::{convert::TryInto, ops::Deref};
use zerocopy::{
    Immutable, IntoBytes, KnownLayout, LittleEndian, U16, U32, U64,
};

/// Magic value when reading the caboose
pub const CABOOSE_MAGIC: u32 = 0xCAB0_005E;

/// Value for [`ImageHeader::magic`]
///
/// There are two generations of value, but they have the same header layout.
pub const POSSIBLE_HEADER_MAGIC: [u32; 2] = [0x15356637, 0x64_CE_D6_CA];

/// Possible offsets for the image header relative to the beginning of flash
///
/// The exact offset depends on MCU and versions of the PAC crates.
///
/// - 0xbc and 0xc0 are possible values for the STM32G0
/// - 0x298 is for the STM32H7
/// - 0x130 is for the LPC55
pub const POSSIBLE_IMAGE_HEADER_OFFSETS: [u32; 4] = [0xbc, 0xc0, 0x130, 0x298];

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct TaskDesc {
    pub entry_point: u32,
    pub initial_stack: u32,
}

/// A point in time from the kernel's precision timer (`ptime` feature), in
/// ticks. See `PTIME_TICKRATE`.
#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct Instant(pub u64);

/// A span of time from the kernel's precision timer (`ptime` feature), in
/// ticks. See `PTIME_TICKRATE`.
#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct Duration(pub u64);

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct Task {
    pub state: TaskState,
    pub generation: GenOrRestartCount,
    pub priority: Priority,
    pub descriptor: Ptr,
    pub timer: TimerState,
}

impl Task {
    // Reads a snapshot of the task table (the Task Control Blocks) from target
    /// memory.
    ///
    /// Tasks are returned in index order.
    pub fn load_tcbs(
        hubris: &humility::hubris::HubrisArchive,
        core: &mut dyn humility::core::Core,
        task_table_base: u32,
        task_count: usize,
        task_t: &humility::hubris::HubrisStruct,
    ) -> Result<Vec<Self>> {
        let taskblock = {
            let mut taskblock = vec![0; task_t.size * task_count];
            core.read_bulk(task_table_base, &mut taskblock)?;
            taskblock
        };

        let mut tasks = Vec::with_capacity(task_count);
        for i in 0..task_count {
            let offs = i * task_t.size;

            let task: Self = reflect::load(hubris, &taskblock, task_t, offs)?;
            tasks.push(task);
        }

        Ok(tasks)
    }
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Hash, Load)]
pub struct Generation(pub u8);

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct Priority(pub u8);

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct Timestamp(pub u64);

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct NotificationSet(pub u32);

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub struct TimerState {
    pub deadline: Option<Timestamp>,
    pub to_post: NotificationSet,
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum TaskState {
    /// Task is healthy and can be scheduled subject to the `SchedState`
    /// requirements.
    Healthy(SchedState),
    /// Task has been stopped by a fault and must not be scheduled without
    /// intervention.
    Faulted {
        /// Information about the fault.
        fault: FaultInfo,
        /// Record of the previous healthy state at the time the fault was
        /// taken.
        original_state: SchedState,
    },
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum SchedState {
    /// This task is ignored for scheduling purposes.
    Stopped,
    /// This task could be scheduled on the CPU.
    Runnable,
    /// This task is blocked waiting to deliver a message to the given task.
    InSend(TaskId),
    /// This task is blocked waiting for a reply from the given task.
    InReply(TaskId),
    /// This task is blocked waiting for messages, either from any source
    /// (`None`) or from a particular sender only.
    InRecv(Option<TaskId>),
}

#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub enum Addr {
    /// A 32-bit target address
    Bits32(u32),
    /// A 64-bit target address
    Bits64(u64),
}

impl fmt::LowerHex for Addr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Addr::Bits32(b32) => <u32 as fmt::LowerHex>::fmt(b32, f),
            Addr::Bits64(b64) => <u64 as fmt::LowerHex>::fmt(b64, f),
        }
    }
}

impl Load for Addr {
    fn from_value(v: &Value) -> Result<Self> {
        // This exists to accomodate the work-in-progress target-bitwidth
        // agnosticism.
        //
        // See https://github.com/oxidecomputer/hubris/issues/2706, as well as
        // https://github.com/oxidecomputer/hubris/pull/2703 for details on
        // what these changes support. We look for EITHER a 4-byte or 8-byte
        // primitive (which can be any of `u32`, `u64`, or `usize`, depending
        // on context), OR a newtype `Addr(usize)`, which is what the above
        // changes introduce.
        let res = match v {
            Value::Base(base) => match base {
                Base::U32(b32) => Self::Bits32(*b32),
                Base::U64(b64) => Self::Bits64(*b64),
                other => {
                    bail!(
                        "expected an address to EITHER be a 4-byte or 8-byte \
                         primitive, instead found {other:?}."
                    );
                }
            },
            Value::Tuple(tuple)
                if tuple.name() == "Addr"
                    && let [single] = tuple.deref() =>
            {
                match single {
                    Value::Base(Base::U32(b32)) => Self::Bits32(*b32),
                    Value::Base(Base::U64(b64)) => Self::Bits64(*b64),
                    other => {
                        bail!(
                            "expected an `Addr` newtype to contain EITHER a \
                             4-byte or 8-byte primitive, instead found \
                             {other:?}."
                        );
                    }
                }
            }
            other => {
                bail!(
                    "Attempted to load an address, but found none of the \
                     usual suspects, instead found {other:?}."
                );
            }
        };
        Ok(res)
    }
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum FaultInfo {
    /// The task has violated memory access rules. This may have come from a
    /// memory protection fault while executing the task (in the case of
    /// `source` `User`), from overflowing a stack, or from checks on kernel
    /// syscall arguments (`source` `Kernel`).
    MemoryAccess {
        /// Problematic address that the task accessed, or asked the kernel to
        /// access. This is `Option` because there are cases of processor
        /// protection faults that don't provide a precise address.
        address: Option<Addr>,
        /// Origin of the fault.
        source: FaultSource,
    },
    /// A task has overflowed its stack. We can always determine the bad
    /// stack address, but we can't determine the PC
    StackOverflow { address: Addr },
    /// A task has induced a bus error
    BusError { address: Option<Addr>, source: FaultSource },
    /// Divide-by-zero
    DivideByZero,
    /// Attempt to execute non-executable memory
    IllegalText,
    /// Execution of an illegal instruction
    IllegalInstruction,
    /// Other invalid operation, with 32-bit code
    InvalidOperation(u32),
    /// Arguments passed to a syscall were invalid. TODO: this should become
    /// more descriptive, it's a placeholder.
    SyscallUsage(UsageError),
    /// A task has explicitly aborted itself with a panic.
    Panic,
    /// A fault has been injected into this task by another task
    Injected(TaskId),
    /// A fault has been delivered by a server task.
    FromServer(TaskId, ReplyFaultReason),
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum UsageError {
    /// A program used an undefined syscall number.
    BadSyscallNumber,
    /// A program specified a slice as a syscall argument, but the slice is
    /// patently invalid: it is either unaligned for its type, or it is
    /// expressed such that it would wrap around the end of the address space.
    /// Neither of these conditions is ever legal, so this represents a
    /// malfunction in the caller.
    InvalidSlice,
    /// A program named a task ID that will never be valid, as it's out of
    /// range.
    TaskOutOfRange,
    /// A program named a valid task ID, but attempted to perform an operation
    /// on it that is illegal or otherwise forbidden.
    IllegalTask,
    LeaseOutOfRange,
    OffsetOutOfRange,
    NoIrq,
    BadKernelMessage,
}

#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum FaultSource {
    /// User code did something that was intercepted by the processor.
    User,
    /// User code asked the kernel to do something bad on its behalf.
    Kernel,
}

/// Reasons a server might cite when using the `REPLY_FAULT` syscall.
#[derive(Copy, Clone, Debug, Eq, PartialEq, Load)]
pub enum ReplyFaultReason {
    /// The message indicated some operation number that is unknown to the
    /// server -- which almost certainly indicates that the client intended the
    /// message for a different kind of server.
    UndefinedOperation = 0,
    /// The message sent by the client had the wrong size to even attempt
    /// parsing by the server -- either too short or too long. (Because most
    /// messages are fixed size, it currently doesn't seem useful to distinguish
    /// between too-short and too-long.)
    BadMessageSize = 1,
    /// The server attempted to parse the message, and couldn't. This may
    /// indicate an enum with an illegal value, or a more nuanced error on
    /// operations that use serde encoding.
    BadMessageContents = 2,
    /// The client did not provide the leases required for the operation, or
    /// provided them with the wrong attributes.
    BadLeases = 3,
    /// The client did not provide a reply buffer large enough to receive the
    /// server's reply, despite this information being implied by the IPC
    /// protocol.
    ReplyBufferTooSmall = 4,

    /// Application-defined: The client attempted to operate on a resource that
    /// is not available to them due to mandatory access control or other type
    /// of access validation.
    AccessViolation = 5,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub enum GenOrRestartCount {
    Gen(Generation),
    RestartCount(u32),
}

impl From<GenOrRestartCount> for u32 {
    fn from(g: GenOrRestartCount) -> Self {
        match g {
            GenOrRestartCount::Gen(g) => u32::from(g.0),
            GenOrRestartCount::RestartCount(x) => x,
        }
    }
}

impl humility::reflect::Load for GenOrRestartCount {
    fn from_value(v: &Value) -> Result<Self> {
        // At the time of this writing, we're in the midst of transitioning from
        // storing 6-bit generations in the kernel to storing 32-bit restart
        // counts, where the bottom 6 bits give the generation. Handle both
        // shapes here.
        if let Ok(g) = Generation::from_value(v) {
            Ok(Self::Gen(g))
        } else if let Ok(n) = u32::from_value(v) {
            Ok(Self::RestartCount(n))
        } else {
            bail!("unexpected generation/restart count shape: {:?}", v);
        }
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub struct TaskId(pub u16);

impl TaskId {
    // TODO: these assume structure of the task ID that should, ideally, come
    // from debug info... but it's currently not in there.

    pub const KERNEL: Self = Self(0xFFFF);

    pub fn index(self) -> usize {
        usize::from(self.0 & 0x3FF)
    }

    pub fn generation(self) -> u8 {
        (self.0 >> 10) as u8
    }
}

impl std::fmt::Display for TaskId {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "#{}/gen{}", self.index(), self.generation())
    }
}

impl humility::reflect::Load for TaskId {
    fn from_value(v: &Value) -> Result<Self> {
        // In some older kernel cores there's a single case where a task ID is
        // represented as a u32 rather than a tuple struct. Handle this by
        // allowing a tuple struct or a basetype here.
        let v = v
            .as_1tuple()
            .and_then(|v| v.as_base())
            .or_else(|_| v.as_base())
            .map_err(|_| anyhow!("unexpected form for TaskId: {:?}", v))?;

        // Accept either a u16, or a u32 that fits into a u16.
        let bits = if let Some(bits) = v.as_u16() {
            bits
        } else if let Some(bits) = v.as_u32() {
            bits.try_into()?
        } else {
            bail!("task ID not 16 bits");
        };
        Ok(Self(bits))
    }
}

/// Double of the struct from `ringbuf`.
///
/// The Hubris equivalent has a type parameter. We're dynamic instead: the
/// `payload` is just read in as a generic `Value`.
#[derive(Clone, Debug, Load)]
pub struct RingbufEntry {
    pub line: u16,
    pub generation: u16,
    pub count: RingbufCount,
    pub payload: Value,
}

#[derive(Clone, Debug)]
pub struct RingbufCount(pub Option<u64>);

impl humility::reflect::Load for RingbufCount {
    fn from_value(v: &Value) -> Result<Self> {
        match v.as_base()? {
            Base::U0 => Ok(Self(None)),
            Base::U8(v) => Ok(Self(Some(u64::from(*v)))),
            Base::U16(v) => Ok(Self(Some(u64::from(*v)))),
            Base::U32(v) => Ok(Self(Some(u64::from(*v)))),
            Base::U64(v) => Ok(Self(Some(*v))),
            _ => bail!("not an unsigned integer: {v:?}"),
        }
    }
}

impl std::fmt::Display for RingbufCount {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self.0 {
            Some(v) => v.fmt(f),
            None => "()".fmt(f),
        }
    }
}

/// Double of the struct from `ringbuf`.
///
/// The Hubris equivalent has a type parameter. We're dynamic instead; see
/// `RingbufEntry`.
#[derive(Clone, Debug, Load)]
pub struct Ringbuf {
    pub last: Option<u32>,
    pub buffer: Vec<RingbufEntry>,
}

/// Double of the struct from `ringbuf`.
#[derive(Clone, Debug)]
pub struct CountedRingbuf {
    pub ringbuf: Option<Ringbuf>,
    pub counters: Counters,
}

/// Double of counter structs generated the `counters` crate in Hubris.
#[derive(Clone, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
pub struct Counters {
    #[cfg_attr(feature = "serde", serde(flatten))]
    pub counts: IndexMap<String, CounterVariant>,
}

/// The counter for one variant in a set of [`Counters`].
#[derive(Clone, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[cfg_attr(feature = "serde", serde(untagged))]
pub enum CounterVariant {
    /// A single variant atomic counter.
    Single(u32),
    /// A nested set of counters, as generated by a variant annotated with
    /// `#[count(children)]`.
    Nested(Counters),
}

#[derive(Clone, Debug, Load)]
#[load(check_name)]
pub struct ClaimOnceCell<T: Load> {
    pub cell: UnsafeCell<T>,
}

#[derive(Clone, Debug, Load)]
#[load(check_name)]
pub struct StaticCell<T: Load> {
    pub cell: UnsafeCell<T>,
}

#[derive(Clone, Debug, Load)]
#[load(check_name)]
pub struct UnsafeCell<T: Load> {
    pub value: T,
}

/// Double of `core::mem::MaybeUninit`.
///
/// `load_union` presents a `MaybeUninit` as a struct named for the union with a
/// single `value` member, whatever wrappers the toolchain put around the
/// payload in DWARF, so this stays a plain derived `Load`.
#[derive(Clone, Debug, Load)]
#[load(check_name)]
pub struct MaybeUninit<T: Load> {
    pub value: T,
}

/// Double of the struct from `udprpc`
#[derive(Copy, Clone, Debug, IntoBytes, Immutable)]
#[repr(C)]
pub struct RpcHeader {
    pub image_id: U64<LittleEndian>,
    pub task: U16<LittleEndian>,
    pub op: U16<LittleEndian>,
    pub nreply: U16<LittleEndian>,
    pub nbytes: U16<LittleEndian>,
}

/// Double of the `nprpc::flat` types
pub mod nprpc_schema;

/// Double of the RPC types from `hiffy` (with the `net` feature enabled)
pub mod hiffy {
    use super::*;

    #[derive(Copy, Clone, Debug, IntoBytes, Immutable, KnownLayout)]
    #[repr(C)]
    pub struct RpcHeader {
        pub image_id: U64<LittleEndian>,
        pub version: U16<LittleEndian>,
        pub operation: U16<LittleEndian>,
        pub arg: U32<LittleEndian>,
    }
}

impl humility::reflect::Load for CountedRingbuf {
    fn from_value(v: &Value) -> Result<Self> {
        let rb_struct = v.as_struct()?;
        anyhow::ensure!(
            // N.B. that we only check that the name *starts* with
            // `CountedRingbuf`, as the actual `CountedRingbuf` type will be
            // generic over the entry type.
            rb_struct.name().starts_with("CountedRingbuf"),
            "expected CountedRingbuf, got {:?}",
            rb_struct.name()
        );

        // This is optional, as the `ringbuf` crate may have been compiled with
        // the "disabled" feature flag. In this case, we record event counts,
        // but don't compile in the actual ringbufs.
        let ringbuf = rb_struct
            .get("ringbuf")
            .ok()
            .map(|value| {
                let cell = StaticCell::from_value(value)?;
                let ringbuf = Ringbuf::from_value(&cell.cell.value)?;
                Ok::<_, anyhow::Error>(ringbuf)
            })
            .transpose()?;
        let counters = Counters::from_value(&rb_struct["counters"])?;
        Ok(Self { ringbuf, counters })
    }
}

impl humility::reflect::Load for Counters {
    fn from_value(v: &Value) -> Result<Self> {
        // https://github.com/oxidecomputer/hubris/commit/b6ba19bcf644bba1b22b3ca8e3e88b8e64795eed
        // added a manual implementation of counters that are an array of
        // `AtomicU32`s, rather than a struct of `AtomicU32`s. We will likely
        // hope to support this as a first-class derive option.
        let result = if let Ok(count_struct) = v.as_struct() {
            // For now, we first try to see if the counter impl is a struct
            // containing `AtomicU32`s...
            count_struct
                .iter()
                .map(|(name, value)| {
                    let value = CounterVariant::from_value(value)
                        .with_context(|| format!("failed to read {name}"))?;
                    Ok((name.to_string(), value))
                })
                .collect::<Result<IndexMap<_, _>>>()
                .map(|counts| Self { counts })
        } else if let Ok(arr) = v.as_array() {
            // Failing that, we check to see if the counters are instead in an
            // array shape.
            arr.iter()
                .enumerate()
                .map(|(idx, value)| {
                    let value = CounterVariant::from_value(value)
                        .with_context(|| format!("failed to read {idx}"))?;
                    Ok((idx.to_string(), value))
                })
                .collect::<Result<IndexMap<_, _>>>()
                .map(|counts| Self { counts })
        } else {
            // If it's not a struct or array of purely AtomicU32s, then there's
            // not much we can do. Attempt to provide a helpful error.
            Err(anyhow::format_err!(
                "Attempted to load counters, but encountered an unexpected form \
                that was neither a struct nor an array of AtomicU32s"
            ))
        };

        result.context("failed to load counters")
    }
}

impl fmt::Display for Counters {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_padded("", "", 0, f)
    }
}

impl Counters {
    pub fn total(&self) -> usize {
        self.counts.values().map(CounterVariant::total).sum()
    }

    pub fn sort_by(
        &mut self,
        cmp: &mut impl FnMut(
            &String,
            &CounterVariant,
            &String,
            &CounterVariant,
        ) -> std::cmp::Ordering,
    ) {
        for v in self.counts.values_mut() {
            if let CounterVariant::Nested(c) = v {
                c.sort_by(cmp);
            }
        }
        self.counts.sort_by(cmp);
    }

    pub fn display_padded<'a>(
        &'a self,
        pad: &'a str,
    ) -> impl fmt::Display + 'a {
        struct PaddedCtrs<'a> {
            ctrs: &'a Counters,
            pad: &'a str,
        }
        impl fmt::Display for PaddedCtrs<'_> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                if self.ctrs.total() == 0 && !f.alternate() {
                    return Ok(());
                }
                self.ctrs.fmt_padded(self.pad, "", 0, f)
            }
        }

        PaddedCtrs { ctrs: self, pad }
    }

    fn fmt_padded(
        &self,
        pad: &str,
        prefix: &str,
        indent: usize,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let mut has_written_any = false;
        for (name, counter) in &self.counts {
            let total = counter.total();
            if total == 0 && !f.alternate() {
                continue;
            }
            if has_written_any || indent > 0 {
                f.write_str("\n")?;
            } else {
                has_written_any = true
            };
            counter.fmt_padded(pad, prefix, name, indent, f)?;
        }

        Ok(())
    }
}

impl humility::reflect::Load for CounterVariant {
    fn from_value(value: &Value) -> Result<Self> {
        // `core::convert::Infallible`` generates `()` as its counter type.
        if let Ok(Base::U0) = value.as_base() {
            return Ok(Self::Single(0));
        }

        // Starting in Rust 1.96, `Atomic` types now are aliases of
        // `Atomic<N>`.
        //
        // See https://github.com/rust-lang/rust/pull/153015 for details.
        let is_atomic_u32 = |name: &str| {
            // Pre-hubris#2775
            let legacy = name.starts_with("AtomicU32");
            // Post-hubris#2775
            let generic = name == "Atomic<u32>";
            legacy || generic
        };

        // If the value is directly an AtomicU32, we treat it as a single
        // counter value.
        if let Ok(counter) = value.as_struct()
            && is_atomic_u32(counter.name())
        {
            let cell = UnsafeCell::<u32>::from_value(&counter["v"])
                .context("ringbuf count must be a u32")?;
            return Ok(Self::Single(cell.value));
        }

        // If it's not a (single) `AtomicU32`, it may be a struct or array of
        // `AtomicU32`s, so treat it as nested and attempt to load it as such.
        Ok(Self::Nested(Counters::from_value(value)?))
    }
}

impl CounterVariant {
    pub fn total(&self) -> usize {
        match self {
            Self::Single(n) => *n as usize,
            Self::Nested(counts) => {
                counts.counts.values().map(Self::total).sum()
            }
        }
    }

    pub fn display_padded<'a>(
        &'a self,
        pad: &'a str,
    ) -> impl fmt::Display + 'a {
        struct PaddedCtrs<'a> {
            ctrs: &'a CounterVariant,
            pad: &'a str,
        }
        impl fmt::Display for PaddedCtrs<'_> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                if self.ctrs.total() == 0 && !f.alternate() {
                    return Ok(());
                }
                self.ctrs.fmt_padded(self.pad, "", "", 0, f)
            }
        }

        PaddedCtrs { ctrs: self, pad }
    }

    fn fmt_padded(
        &self,
        pad: &str,
        prefix: &str,
        name: &str,
        indent: usize,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let total_len = f.width().unwrap_or(8);
        let total = self.total();
        let print_arrow = |f: &mut fmt::Formatter<'_>| {
            if indent == 0 {
                Ok(())
            } else if total == 0 {
                write!(f, "|{:>indent$} ", "")
            } else {
                // highlight non-zero variants
                write!(f, "+{:->indent$} ", ">")
            }
        };

        match self {
            CounterVariant::Single(_) => {
                write!(f, "{pad}{total:>total_len$} ")?;
                if f.alternate() {
                    print_arrow(f)?;
                }
                write!(f, "{prefix}{name}")?;
                for _ in 0..prefix.matches('(').count() {
                    f.write_str(")")?;
                }
            }
            CounterVariant::Nested(counts) if f.alternate() => {
                write!(f, "{pad}{total:>total_len$} ")?;
                print_arrow(f)?;
                write!(f, "{prefix}{name}(_)",)?;
                for _ in 0..prefix.matches('(').count() {
                    f.write_str(")")?;
                }
                counts.fmt_padded(pad, &format!("{name}("), indent + 4, f)?;
            }
            CounterVariant::Nested(counts) => {
                counts.fmt_padded(
                    pad,
                    &format!("{prefix}{name}("),
                    indent,
                    f,
                )?;
            }
        }
        Ok(())
    }
}
