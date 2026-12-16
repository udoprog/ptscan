use crate::{
    filter_expr::{self, Binary},
    pointer, ty, value, Address, AddressRange, BlockError, ProcessId, ScanValuesError, Size,
    ThreadId, Type, Value, ValueExpr,
};
use std::{io, num};

#[derive(because::Error)]
pub struct Error {
    message: Message,
    source: Option<Box<Source>>,
}

#[derive(because::Message)]
pub(crate) enum Message {
    #[message("system error")]
    System,
    #[cfg(windows)]
    #[message("bad region state: {0}")]
    BadRegionState(u32),
    #[cfg(windows)]
    #[message("bad region type: {0}")]
    BadRegionType(u32),
    #[message("read underflow")]
    ReadUnderflow,
    #[message("buffer too small, expected {0} bytes but got {1}")]
    BufferOverflow(usize, usize),
    #[message("failed to open process: {0}")]
    OpenProcess(ProcessId),
    #[message("failed to build thread interface: {0}")]
    BuildThread(ThreadId),
    #[message("failed to extract thread stack for thread: {0}")]
    ThreadStack(ThreadId),
    #[message("failed to scan for thread exit")]
    ScanForExit,
    #[cfg(windows)]
    #[message("failed to resolved address through thread teb with status: {0}")]
    ThreadTebError(i32),
    #[message("failed to convert number to address")]
    AddressConversion,
    #[message("value missing numeric base, like 42u64")]
    ValueMissingBase,
    #[cfg(target_os = "linux")]
    #[message("failed to convert address into native pointer")]
    PointerConversionError,
    #[message("cannot determine type of: {0}")]
    TypeInference(Box<ValueExpr>),
    #[message("cannot determine type of: {0}")]
    BinaryTypeInference(Box<Binary>),
    #[cfg_attr(not(target_os = "linux"), allow(dead_code))]
    #[message("not supported on this platform")]
    Unsupported,
    #[message("listing memory regions")]
    MemoryRegions,
    #[message("parsing filter")]
    ParseFilter,
    #[message("parsing value expression")]
    ParseValueExpr,
    #[message("parsing pointer")]
    ParsePointer,
    #[message("parsing value")]
    ParseValue,
    #[message("converting literal")]
    Literal,
    #[message("compiling regular expression")]
    Regex,
    #[message("cannot use expression {0} as a regular expression")]
    RegexExpression(Box<str>),
    #[message("cannot get address of: {0}")]
    AddressOf(Box<str>),
    #[message("cannot determine type of expression: {0}")]
    CastTypeInference(Box<ValueExpr>),
    #[message("incompatible types in expression: {} {} {}", .0.0, .0.1, .0.2)]
    IncompatibleTypes(Box<(Type, Box<str>, Type)>),
    #[message("conflicting types for value: {} and {} in: {}", .0.0, .0.1, .0.2)]
    ConflictingValueTypes(Box<(Type, Type, Box<str>)>),
    #[message("bad operation: {} {} {}", .0.0, .0.1, .0.2)]
    BadOperation(Box<(Value, &'static str, Value)>),
    #[message("output buffer too small")]
    EncodeOutputFull,
    #[message("encountered unmappable character: {0}")]
    EncodeUnmappable(char),
    #[message("adding address `{0}` + read buffer size `{1}` overflowed")]
    AddressOverflow(Address, Size),
    #[message("converting read buffer size")]
    ReadBufferSize,
    #[message("tried to decode unsized {0} as sized")]
    DecodeUnsized(Type),
    #[message("tried to decode sized {0} as unsized")]
    DecodeSized(Type),
    #[message("converting integer")]
    IntegerConversion,
    #[message("building result addresses")]
    ResultAddresses,
    #[message("expanding scan values")]
    ScanValues,
    #[message("listing processes")]
    ListProcesses,
    #[message("failed to get module name")]
    ModuleName,
    #[message("failed to get module info")]
    ModuleInfo,
    #[message("for some reason, the stack {0:?} is not aligned with {1}")]
    StackNotAligned(AddressRange, Size),
    #[message("adding stack base `{0}` + to stack offset `{1}` overflowed")]
    StackOffsetOverflow(Address, Size),
    #[message("argument length mismatch, addresses ({0}) != values ({1}) or initial ({2})")]
    ArgumentLengthMismatch(usize, usize, usize),
    #[message("cannot rescan more than {} results", u32::MAX)]
    TooManyResults,
    #[message("last values are not stored per result")]
    LastNotDense,
    #[message("window span {0} exceeds the buffer")]
    WindowSpan(usize),
    #[message("result index {0} out of range")]
    ResultIndex(usize),
    #[message("missing expression for value type")]
    MissingValueExpr,
    #[message("initial scan into {0} existing results")]
    InitialScanNotEmpty(usize),
    #[message("cannot scan for none")]
    ScanForNone,
    #[message("bytes `{0}` + range size `{1}` overflowed")]
    BytesOverflow(Size, Size),
    #[message("base `{0}` + offset `{1}` out of range")]
    BaseOffsetOverflow(Address, usize),
    #[message("BUG: address did not increase during scan: {0} -> {1}")]
    AddressNotIncreasing(Address, Address),
    #[message("BUG: attempt to advance by 0 bytes")]
    AdvanceByZero,
    #[cfg(windows)]
    #[message("stack base `{0}` is smaller than stack limit `{1}`")]
    StackBounds(Address, Address),
    #[message("range {0:?} is not supported with alignment `{1}`")]
    RangeAlignment(AddressRange, usize),
    #[message("pointer scan visited too many pointers")]
    PointerScanOverflow,
    #[message("could not resolve pointer base to address")]
    PointerBase,
}

#[derive(Debug, because::Source)]
enum Source {
    Io(io::Error),
    FilterLexer(filter_expr::lexer::Error),
    PointerLexer(pointer::lexer::Error),
    FromBigInt(value::FromBigIntError),
    FromBigDecimal(value::FromBigDecimalError),
    ParseType(ty::ParseTypeError),
    ValueParse(ty::ValueParseError),
    Regex(regex::Error),
    TryFromInt(num::TryFromIntError),
    Block(BlockError),
    ScanValues(ScanValuesError),
    Nested(Error),
}

impl Error {
    /// Get last system error.
    pub fn last_system_error() -> Self {
        Self::from(io::Error::last_os_error())
    }

    /// The underlying system error, if this is one.
    pub(crate) fn io_error(&self) -> Option<&io::Error> {
        match self.source.as_deref() {
            Some(Source::Io(e)) => Some(e),
            _ => None,
        }
    }

    /// Access the underlying raw OS error.
    pub fn raw_os_error(&self) -> Option<i32> {
        self.io_error()?.raw_os_error()
    }

    /// The process does not exist or may not be opened by this user.
    pub fn is_process_unavailable(&self) -> bool {
        crate::platform::process_unavailable(self)
    }

    /// The operation is not supported on this platform.
    pub fn is_unsupported(&self) -> bool {
        matches!(self.message, Message::Unsupported)
    }

    /// The type of a value expression could not be determined.
    pub fn is_type_inference(&self) -> bool {
        matches!(self.message, Message::TypeInference(..))
    }
}

impl From<io::Error> for Error {
    fn from(error: io::Error) -> Self {
        Self {
            message: Message::System,
            source: Some(Box::new(Source::Io(error))),
        }
    }
}

impl From<num::TryFromIntError> for Error {
    fn from(error: num::TryFromIntError) -> Self {
        Self {
            message: Message::IntegerConversion,
            source: Some(Box::new(Source::from(error))),
        }
    }
}

impl From<BlockError> for Error {
    fn from(error: BlockError) -> Self {
        Self {
            message: Message::ResultAddresses,
            source: Some(Box::new(Source::from(error))),
        }
    }
}

impl From<ScanValuesError> for Error {
    fn from(error: ScanValuesError) -> Self {
        Self {
            message: Message::ScanValues,
            source: Some(Box::new(Source::from(error))),
        }
    }
}

impl From<value::FromBigIntError> for Error {
    fn from(error: value::FromBigIntError) -> Self {
        Self {
            message: Message::Literal,
            source: Some(Box::new(Source::from(error))),
        }
    }
}

impl From<value::FromBigDecimalError> for Error {
    fn from(error: value::FromBigDecimalError) -> Self {
        Self {
            message: Message::Literal,
            source: Some(Box::new(Source::from(error))),
        }
    }
}

impl From<std::convert::Infallible> for Error {
    fn from(error: std::convert::Infallible) -> Self {
        match error {}
    }
}
