use crate::{filter_expr::Binary, ProcessId, ThreadId, ValueExpr};
use std::io;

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
}

#[derive(Debug, because::Source)]
enum Source {
    Io(io::Error),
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
            None => None,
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

impl From<std::convert::Infallible> for Error {
    fn from(error: std::convert::Infallible) -> Self {
        match error {}
    }
}
