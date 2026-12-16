use crate::{
    filter_expr::{self, Binary},
    pointer, ty, value, Address, ProcessId, Size, ThreadId, Type, Value, ValueExpr,
};
use std::{fmt, io, num};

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
    Process(ProcessError),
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

/// An error from process code which hasn't moved to [`Error`] yet.
// TODO: remove once the process and platform code returns `Error`.
pub(crate) struct ProcessError(anyhow::Error);

impl From<anyhow::Error> for ProcessError {
    fn from(error: anyhow::Error) -> Self {
        Self(error)
    }
}

impl fmt::Debug for ProcessError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.0, f)
    }
}

impl fmt::Display for ProcessError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.0, f)
    }
}

impl std::error::Error for ProcessError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.0.source()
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
