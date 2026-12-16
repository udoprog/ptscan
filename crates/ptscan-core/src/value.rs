use crate::{
    error::{Error, Message},
    utils::{EscapeString, Hex},
    Address, Encoding, PointerInfo, PointerWidth, Type,
};
use because::Context as _;
use num_bigint::Sign;
use serde::{Deserialize, Serialize};
use std::{cmp, fmt, iter, mem, str};

macro_rules! numeric_op {
    ($a:ident $op:tt $b:ident, $checked_op:ident) => {
        numeric_op!(@a $a $op $b, $checked_op, {
            [Pointer, Address],
            [U8, u8],
            [I8, i8],
            [U16, u16],
            [I16, i16],
            [U32, u32],
            [I32, i32],
            [U64, u64],
            [I64, i64],
            [U128, u128],
            [I128, i128]
        })
    };

    (@a $a:ident $op:tt $b:ident, $checked_op:ident, {$([$variant:ident, $ty:ty]),*}) => {
        match ($a, $b) {
            $((Self::$variant(lhs), Self::$variant(rhs)) => lhs.$checked_op(rhs).map(Self::$variant),)*
            (Self::F32(lhs), Self::F32(rhs)) => Some(Self::F32(lhs $op rhs)),
            (Self::F64(lhs), Self::F64(rhs)) => Some(Self::F64(lhs $op rhs)),
            (Self::None, _) | (_, Self::None) => None,
            (lhs, rhs) => return Err(Error::from(Message::BadOperation(Box::new((lhs, stringify!($op), rhs))))),
        }
    };
}

#[derive(because::Error)]
pub struct FromBigIntError {
    message: FromBigIntMessage,
}

#[derive(because::Message)]
#[message("failed to convert bigint `{0}` into type {1}")]
struct FromBigIntMessage(num_bigint::BigInt, Type);

#[derive(because::Error)]
pub struct FromBigDecimalError {
    message: FromBigDecimalMessage,
}

#[derive(because::Message)]
#[message("failed to convert bigdecimal `{0}` into type {1}")]
struct FromBigDecimalMessage(bigdecimal::BigDecimal, Type);

/// A single dynamic literal value.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", tag = "type", content = "value")]
#[derive(Default)]
pub enum Value {
    #[default]
    None,
    Pointer(Address),
    U8(u8),
    I8(i8),
    U16(u16),
    I16(i16),
    U32(u32),
    I32(i32),
    U64(u64),
    I64(i64),
    U128(u128),
    I128(i128),
    F32(f32),
    F64(f64),
    String(String),
    Bytes(Vec<u8>),
}

impl Value {
    /// Convert into the reference value equivalent.
    pub fn as_ref(&self) -> ValueRef<'_> {
        match *self {
            Self::None => ValueRef::None,
            Self::Pointer(address) => ValueRef::Pointer(address),
            Self::U8(value) => ValueRef::U8(value),
            Self::I8(value) => ValueRef::I8(value),
            Self::U16(value) => ValueRef::U16(value),
            Self::I16(value) => ValueRef::I16(value),
            Self::U32(value) => ValueRef::U32(value),
            Self::I32(value) => ValueRef::I32(value),
            Self::U64(value) => ValueRef::U64(value),
            Self::I64(value) => ValueRef::I64(value),
            Self::U128(value) => ValueRef::U128(value),
            Self::I128(value) => ValueRef::I128(value),
            Self::F32(value) => ValueRef::F32(value),
            Self::F64(value) => ValueRef::F64(value),
            Self::String(ref value) => ValueRef::String(value.as_str()),
            Self::Bytes(ref value) => ValueRef::Bytes(value.as_slice()),
        }
    }

    /// Test if this value is something.
    pub fn is_some(&self) -> bool {
        !matches!(self, Value::None)
    }

    pub fn is_none(&self) -> bool {
        matches!(self, Value::None)
    }

    /// Test if value is of the given type.
    pub fn is(&self, ty: Type) -> bool {
        matches!(
            (self, ty),
            (Self::None, Type::None)
                | (Self::Pointer(..), Type::Pointer(..))
                | (Self::U8(..), Type::U8)
                | (Self::I8(..), Type::I8)
                | (Self::U16(..), Type::U16)
                | (Self::I16(..), Type::I16)
                | (Self::U32(..), Type::U32)
                | (Self::I32(..), Type::I32)
                | (Self::U64(..), Type::U64)
                | (Self::I64(..), Type::I64)
                | (Self::U128(..), Type::U128)
                | (Self::I128(..), Type::I128)
                | (Self::F32(..), Type::F32)
                | (Self::F64(..), Type::F64)
                | (Self::String(..), Type::String(..))
                | (Self::Bytes(..), Type::Bytes(..))
        )
    }

    /// Unwrap the current value, or return an alternative if this is None.
    pub fn unwrap_or(self, other: Value) -> Self {
        match self {
            Value::None => other,
            value => value,
        }
    }

    /// The currently assumed value is all zero bits in memory.
    ///
    /// This is used for optimizations.
    pub fn is_zero_bits(&self) -> Option<bool> {
        Some(match *self {
            Self::None => return None,
            Self::Pointer(address) => address.is_null(),
            Self::U8(value) => value == 0,
            Self::I8(value) => value == 0,
            Self::U16(value) => value == 0,
            Self::I16(value) => value == 0,
            Self::U32(value) => value == 0,
            Self::I32(value) => value == 0,
            Self::U64(value) => value == 0,
            Self::I64(value) => value == 0,
            Self::U128(value) => value == 0,
            Self::I128(value) => value == 0,
            Self::F32(value) => value == 0f32,
            Self::F64(value) => value == 0f64,
            Self::String(ref s) => s.as_bytes().iter().all(|c| *c == 0),
            Self::Bytes(ref bytes) => bytes.iter().all(|c| *c == 0),
        })
    }

    pub fn sign(&self) -> Sign {
        macro_rules! signed {
            ($expr:expr) => {
                match $expr.signum() {
                    -1 => Sign::Minus,
                    1 => Sign::Plus,
                    _ => Sign::NoSign,
                }
            };
        }

        macro_rules! unsigned {
            ($expr:expr) => {
                if $expr > 0 {
                    Sign::Plus
                } else {
                    Sign::NoSign
                }
            };
        }

        match *self {
            Self::Pointer(address) => {
                if address.is_null() {
                    Sign::NoSign
                } else {
                    Sign::Plus
                }
            }
            Self::U8(value) => unsigned!(value),
            Self::I8(value) => signed!(value),
            Self::U16(value) => unsigned!(value),
            Self::I16(value) => signed!(value),
            Self::U32(value) => unsigned!(value),
            Self::I32(value) => signed!(value),
            Self::U64(value) => unsigned!(value),
            Self::I64(value) => signed!(value),
            Self::U128(value) => unsigned!(value),
            Self::I128(value) => signed!(value),
            _ => Sign::NoSign,
        }
    }

    /// Test if value is aligned by default or not.
    pub fn is_default_aligned(&self) -> bool {
        !matches!(self, Self::String(..) | Self::Bytes(..))
    }

    /// Try to treat the value as an address.
    ///
    /// Returns `None` if this is not possible (e.g. value out of range).
    pub fn as_address(&self) -> Option<Address> {
        use std::convert::TryFrom;

        match *self {
            Self::Pointer(address) => Some(address),
            Self::U8(value) => Some(Address::from(value)),
            Self::I8(value) => Address::try_from(value).ok(),
            Self::U16(value) => Some(Address::from(value)),
            Self::I16(value) => Address::try_from(value).ok(),
            Self::U32(value) => Some(Address::from(value)),
            Self::I32(value) => Address::try_from(value).ok(),
            Self::U64(value) => Some(Address::from(value)),
            Self::I64(value) => Address::try_from(value).ok(),
            Self::U128(value) => Address::try_from(value).ok(),
            Self::I128(value) => Address::try_from(value).ok(),
            _ => None,
        }
    }

    /// Encode the given buffer into a value.
    pub fn encode<P>(&self, pointer: &P, buf: &mut Vec<u8>) -> bool
    where
        P: PointerInfo,
    {
        use byteorder::ByteOrder as _;

        macro_rules! reserve {
            ($len:expr) => {{
                buf.reserve($len);
                buf.extend(iter::repeat(0u8).take($len));
                &mut buf[..$len]
            }};
        }

        match *self {
            Self::None => (),
            Self::Pointer(Address(address)) => {
                let width = pointer.width();
                return width.encode_pointer::<P::ByteOrder>(reserve!(width.size()), address);
            }
            Self::U8(value) => {
                buf.reserve(1);
                buf.push(value);
            }
            Self::I8(value) => {
                buf.reserve(1);
                buf.push(value as u8);
            }
            Self::U16(value) => {
                P::ByteOrder::write_u16(reserve!(2), value);
            }
            Self::I16(value) => {
                P::ByteOrder::write_u16(reserve!(2), value as u16);
            }
            Self::U32(value) => {
                P::ByteOrder::write_u32(reserve!(4), value);
            }
            Self::I32(value) => {
                P::ByteOrder::write_u32(reserve!(4), value as u32);
            }
            Self::U64(value) => {
                P::ByteOrder::write_u64(reserve!(8), value);
            }
            Self::I64(value) => {
                P::ByteOrder::write_u64(reserve!(8), value as u64);
            }
            Self::U128(value) => {
                P::ByteOrder::write_u128(reserve!(16), value);
            }
            Self::I128(value) => {
                P::ByteOrder::write_u128(reserve!(16), value as u128);
            }
            Self::F32(value) => P::ByteOrder::write_f32(reserve!(4), value),
            Self::F64(value) => P::ByteOrder::write_f64(reserve!(8), value),
            Self::String(ref s) => {
                // TODO: use the proper encoding.
                // Currently stops encoding when reaching an unmappable character.
                return Encoding::default().stream_encode(buf, s).is_ok();
            }
            Self::Bytes(ref bytes) => {
                let buf = reserve!(bytes.len());
                buf.clone_from_slice(&bytes[..]);
            }
        }

        true
    }

    /// Cast this value.
    pub fn cast<T>(&self) -> Option<T>
    where
        T: Default + num::FromPrimitive,
    {
        match self {
            Self::U8(value) => T::from_u8(*value),
            Self::I8(value) => T::from_i8(*value),
            Self::U16(value) => T::from_u16(*value),
            Self::I16(value) => T::from_i16(*value),
            Self::U32(value) => T::from_u32(*value),
            Self::I32(value) => T::from_i32(*value),
            Self::U64(value) => T::from_u64(*value),
            Self::I64(value) => T::from_i64(*value),
            Self::U128(value) => T::from_u128(*value),
            Self::I128(value) => T::from_i128(*value),
            _ => Some(T::default()),
        }
    }

    /// Get the size in bytes of this value.
    pub fn size(&self, pointer: &impl PointerInfo) -> Option<usize> {
        Some(match self {
            Self::None => return None,
            Self::Pointer(..) => pointer.width().size(),
            Self::U8(..) => mem::size_of::<u8>(),
            Self::I8(..) => mem::size_of::<i8>(),
            Self::U16(..) => mem::size_of::<u16>(),
            Self::I16(..) => mem::size_of::<i16>(),
            Self::U32(..) => mem::size_of::<u32>(),
            Self::I32(..) => mem::size_of::<i32>(),
            Self::U64(..) => mem::size_of::<u64>(),
            Self::I64(..) => mem::size_of::<i64>(),
            Self::U128(..) => mem::size_of::<u128>(),
            Self::I128(..) => mem::size_of::<i128>(),
            Self::F32(..) => mem::size_of::<f32>(),
            Self::F64(..) => mem::size_of::<f64>(),
            Self::String(..) => return None,
            Self::Bytes(bytes) => bytes.len(),
        })
    }

    /// Convert from a big integer.
    pub fn from_bigint(ty: Type, value: &num_bigint::BigInt) -> Result<Self, FromBigIntError> {
        use num::ToPrimitive;

        let out = match ty {
            Type::Pointer(PointerWidth::Pointer32) => {
                value.to_u32().map(|v| Value::Pointer(Address(v as u64)))
            }
            Type::Pointer(PointerWidth::Pointer64) => {
                value.to_u64().map(|v| Value::Pointer(Address(v)))
            }
            Type::U8 => value.to_u8().map(Value::U8),
            Type::I8 => value.to_i8().map(Value::I8),
            Type::U16 => value.to_u16().map(Value::U16),
            Type::I16 => value.to_i16().map(Value::I16),
            Type::U32 => value.to_u32().map(Value::U32),
            Type::I32 => value.to_i32().map(Value::I32),
            Type::U64 => value.to_u64().map(Value::U64),
            Type::I64 => value.to_i64().map(Value::I64),
            Type::U128 => value.to_u128().map(Value::U128),
            Type::I128 => value.to_i128().map(Value::I128),
            Type::F32 => value.to_f32().map(Value::F32),
            Type::F64 => value.to_f64().map(Value::F64),
            _ => return Ok(Value::None),
        };

        let out = out.ok_or_else(|| FromBigIntError::from(FromBigIntMessage(value.clone(), ty)))?;
        Ok(out)
    }

    /// Convert from a big decimal.
    pub fn from_bigdecimal(
        ty: Type,
        value: &bigdecimal::BigDecimal,
    ) -> Result<Self, FromBigDecimalError> {
        use num_traits::cast::ToPrimitive as _;

        let out = match ty {
            Type::F32 => value.to_f32().map(Value::F32),
            Type::F64 => value.to_f64().map(Value::F64),
            _ => return Ok(Value::None),
        };

        let out =
            out.ok_or_else(|| FromBigDecimalError::from(FromBigDecimalMessage(value.clone(), ty)))?;
        Ok(out)
    }

    pub fn checked_add(self, rhs: Value) -> Result<Option<Value>, Error> {
        let lhs = self;
        Ok(numeric_op!(lhs + rhs, checked_add))
    }

    pub fn checked_sub(self, rhs: Value) -> Result<Option<Value>, Error> {
        let lhs = self;
        Ok(numeric_op!(lhs - rhs, checked_sub))
    }

    pub fn checked_mul(self, rhs: Value) -> Result<Option<Value>, Error> {
        let lhs = self;
        Ok(numeric_op!(lhs * rhs, checked_mul))
    }

    pub fn checked_div(self, rhs: Value) -> Result<Option<Value>, Error> {
        let lhs = self;
        Ok(numeric_op!(lhs / rhs, checked_div))
    }
}

impl str::FromStr for Value {
    type Err = Error;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let (hex, s) = match s.strip_prefix("0x") {
            Some(s) => (true, s),
            None => (false, s),
        };

        let mut it = s.split(['i', 'u']);

        let base = it.next().ok_or(Error::from(Message::ValueMissingBase))?;

        let (s, ty) = match it.next() {
            Some(suffix) => {
                // NB: need to extract full suffix from original input.
                let e = s.len() - suffix.len() - 1;
                (
                    base,
                    str::parse::<Type>(&s[e..]).context(Message::ParseValue)?,
                )
            }
            None => (s, Type::I32),
        };

        let value = if hex { ty.parse_hex(s) } else { ty.parse(s) };
        value.context(Message::ParseValue)
    }
}

impl fmt::Display for Value {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::None => write!(fmt, "none"),
            Self::Pointer(address) => write!(fmt, "{}", address),
            Self::U8(value) => write!(fmt, "{}", value),
            Self::I8(value) => write!(fmt, "{}", value),
            Self::U16(value) => write!(fmt, "{}", value),
            Self::I16(value) => write!(fmt, "{}", value),
            Self::U32(value) => write!(fmt, "{}", value),
            Self::I32(value) => write!(fmt, "{}", value),
            Self::U64(value) => write!(fmt, "{}", value),
            Self::I64(value) => write!(fmt, "{}", value),
            Self::U128(value) => write!(fmt, "{}", value),
            Self::I128(value) => write!(fmt, "{}", value),
            Self::F32(value) => write!(fmt, "{}", value),
            Self::F64(value) => write!(fmt, "{}", value),
            Self::String(string) => write!(fmt, "{}", EscapeString(string)),
            Self::Bytes(bytes) => write!(fmt, "{{{}}}", Hex(bytes)),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize)]
#[serde(rename_all = "snake_case", tag = "type", content = "value")]
pub enum ValueRef<'a> {
    None,
    Pointer(Address),
    U8(u8),
    I8(i8),
    U16(u16),
    I16(i16),
    U32(u32),
    I32(i32),
    U64(u64),
    I64(i64),
    U128(u128),
    I128(i128),
    F32(f32),
    F64(f64),
    String(&'a str),
    Bytes(&'a [u8]),
}

impl ValueRef<'_> {
    /// Convert into the owne value equivalent.
    pub fn to_owned(&self) -> Value {
        match *self {
            Self::None => Value::None,
            Self::Pointer(address) => Value::Pointer(address),
            Self::U8(value) => Value::U8(value),
            Self::I8(value) => Value::I8(value),
            Self::U16(value) => Value::U16(value),
            Self::I16(value) => Value::I16(value),
            Self::U32(value) => Value::U32(value),
            Self::I32(value) => Value::I32(value),
            Self::U64(value) => Value::U64(value),
            Self::I64(value) => Value::I64(value),
            Self::U128(value) => Value::U128(value),
            Self::I128(value) => Value::I128(value),
            Self::F32(value) => Value::F32(value),
            Self::F64(value) => Value::F64(value),
            Self::String(value) => Value::String(value.to_string()),
            Self::Bytes(value) => Value::Bytes(value.to_vec()),
        }
    }
}

impl fmt::Display for ValueRef<'_> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::None => write!(fmt, "none"),
            Self::Pointer(address) => write!(fmt, "{}", address),
            Self::U8(value) => write!(fmt, "{}", value),
            Self::I8(value) => write!(fmt, "{}", value),
            Self::U16(value) => write!(fmt, "{}", value),
            Self::I16(value) => write!(fmt, "{}", value),
            Self::U32(value) => write!(fmt, "{}", value),
            Self::I32(value) => write!(fmt, "{}", value),
            Self::U64(value) => write!(fmt, "{}", value),
            Self::I64(value) => write!(fmt, "{}", value),
            Self::U128(value) => write!(fmt, "{}", value),
            Self::I128(value) => write!(fmt, "{}", value),
            Self::F32(value) => write!(fmt, "{}", value),
            Self::F64(value) => write!(fmt, "{}", value),
            Self::String(string) => write!(fmt, "{}", EscapeString(string)),
            Self::Bytes(bytes) => write!(fmt, "{{{}}}", Hex(bytes)),
        }
    }
}

impl cmp::PartialEq<Value> for ValueRef<'_> {
    fn eq(&self, other: &Value) -> bool {
        match (self, other) {
            (Self::None, Value::None) => true,
            (Self::Pointer(lhs), Value::Pointer(rhs)) => lhs == rhs,
            (Self::U8(lhs), Value::U8(rhs)) => lhs == rhs,
            (Self::I8(lhs), Value::I8(rhs)) => lhs == rhs,
            (Self::U16(lhs), Value::U16(rhs)) => lhs == rhs,
            (Self::I16(lhs), Value::I16(rhs)) => lhs == rhs,
            (Self::U32(lhs), Value::U32(rhs)) => lhs == rhs,
            (Self::I32(lhs), Value::I32(rhs)) => lhs == rhs,
            (Self::U64(lhs), Value::U64(rhs)) => lhs == rhs,
            (Self::I64(lhs), Value::I64(rhs)) => lhs == rhs,
            (Self::U128(lhs), Value::U128(rhs)) => lhs == rhs,
            (Self::I128(lhs), Value::I128(rhs)) => lhs == rhs,
            (Self::F32(lhs), Value::F32(rhs)) => lhs == rhs,
            (Self::F64(lhs), Value::F64(rhs)) => lhs == rhs,
            (Self::String(lhs), Value::String(rhs)) => *lhs == rhs.as_str(),
            (Self::Bytes(lhs), Value::Bytes(rhs)) => *lhs == rhs.as_slice(),
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Value;

    #[test]
    fn test_float_arithmetic() -> anyhow::Result<()> {
        macro_rules! check {
            ($variant:ident) => {{
                let a = Value::$variant(6.0);
                let b = Value::$variant(1.5);
                let zero = Value::$variant(0.0);

                let add = a.clone().checked_add(b.clone())?;
                assert_eq!(add, Some(Value::$variant(7.5)));
                let sub = a.clone().checked_sub(b.clone())?;
                assert_eq!(sub, Some(Value::$variant(4.5)));
                let mul = a.clone().checked_mul(b.clone())?;
                assert_eq!(mul, Some(Value::$variant(9.0)));
                let div = a.clone().checked_div(b)?;
                assert_eq!(div, Some(Value::$variant(4.0)));

                let inf = a.checked_div(zero.clone())?;
                assert!(matches!(inf, Some(Value::$variant(v)) if v.is_infinite()));
                let nan = zero.clone().checked_div(zero)?;
                assert!(matches!(nan, Some(Value::$variant(v)) if v.is_nan()));
            }};
        }

        check!(F32);
        check!(F64);
        Ok(())
    }

    #[test]
    fn test_integer_arithmetic_is_checked() -> anyhow::Result<()> {
        assert_eq!(Value::U8(255).checked_add(Value::U8(1))?, None);
        assert_eq!(Value::U8(0).checked_sub(Value::U8(1))?, None);
        assert_eq!(Value::U8(16).checked_mul(Value::U8(16))?, None);
        assert_eq!(Value::U8(1).checked_div(Value::U8(0))?, None);
        Ok(())
    }

    #[test]
    fn test_mismatched_types_name_the_operator() {
        let cases = [
            (Value::checked_add as fn(_, _) -> _, "+"),
            (Value::checked_sub, "-"),
            (Value::checked_mul, "*"),
            (Value::checked_div, "/"),
        ];

        for (apply, op) in cases {
            let error = apply(Value::F32(1.0), Value::U32(2)).map_err(|e| e.to_string());
            assert_eq!(error, Err(format!("bad operation: 1 {op} 2")));
        }
    }
}
