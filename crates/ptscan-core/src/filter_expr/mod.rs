use crate::{
    error::{Error, Message, ProcessError},
    process::MemoryInformation,
    scanner,
    utils::EscapeString,
    value,
    value_expr::solve,
    AddressRange, Aligned, PointerInfo, ProcessInfo, Proxy, Scanner, Type, TypeHint,
    TypedValueExpr, Unaligned, Value, ValueExpr, ValueRef,
};
use because::Context as _;
use std::fmt;

pub use self::filter_op::FilterOp;
pub use self::special::Special;

pub mod ast;
mod filter_op;
pub(crate) mod lexer;
pub(crate) mod parser;
#[cfg(test)]
mod parser_tests;
pub mod special;

#[derive(Clone, Copy)]
pub struct ValueInfo<'a> {
    pub ty: Type,
    pub value: &'a Value,
}

/// The result of a filter test.
#[derive(Debug, Clone, Copy)]
pub enum Test {
    True,
    False,
    Undefined,
}

impl Test {
    /// Invert the truth value of the test result.
    pub fn invert(self) -> Self {
        match self {
            Self::True => Self::False,
            Self::False => Self::True,
            Self::Undefined => Self::Undefined,
        }
    }
}

impl From<bool> for Test {
    fn from(value: bool) -> Test {
        if value {
            Test::True
        } else {
            Test::False
        }
    }
}

#[derive(Debug, Clone)]
pub enum FilterExpr {
    Binary(Binary),
    All(All),
    Any(Any),
    IsPointer(IsPointer),
    IsType(IsType),
    IsNan(IsNan),
    Not(Not),
    Regex(Regex),
}

impl FilterExpr {
    /// Parse a a string into a filter.
    pub fn parse(input: &str, process: &impl ProcessInfo) -> Result<Self, Error> {
        let expr = parser::parse_filter(input).context(Message::ParseFilter)?;
        expr.into_filter(process)
    }

    pub fn pointer(expr: ValueExpr, process: &impl ProcessInfo) -> Result<Self, Error> {
        Ok(Self::IsPointer(IsPointer::new(expr, process)?))
    }

    pub fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedFilterExpr<'_>, Error> {
        Ok(match self {
            Self::Binary(m) => TypedFilterExpr::Binary(m.type_check(
                pointer,
                initial_type,
                last_type,
                value_type,
            )?),
            Self::All(m) => {
                TypedFilterExpr::All(m.type_check(pointer, initial_type, last_type, value_type)?)
            }
            Self::Any(m) => {
                TypedFilterExpr::Any(m.type_check(pointer, initial_type, last_type, value_type)?)
            }
            Self::IsPointer(m) => TypedFilterExpr::IsPointer(m.type_check(
                pointer,
                initial_type,
                last_type,
                value_type,
            )?),
            Self::IsType(m) => TypedFilterExpr::IsType(m.type_check(
                pointer,
                initial_type,
                last_type,
                value_type,
            )?),
            Self::IsNan(m) => TypedFilterExpr::IsNan(m.type_check(
                pointer,
                initial_type,
                last_type,
                value_type,
            )?),
            Self::Not(m) => {
                TypedFilterExpr::Not(m.type_check(pointer, initial_type, last_type, value_type)?)
            }
            Self::Regex(m) => TypedFilterExpr::Regex(m.type_check(
                pointer,
                initial_type,
                last_type,
                value_type,
            )?),
        })
    }

    pub fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> Result<TypeHint, Error> {
        match self {
            Self::Binary(m) => m.value_type_of(pointer, cast_type),
            Self::All(m) => m.value_type_of(pointer, cast_type),
            Self::Any(m) => m.value_type_of(pointer, cast_type),
            Self::IsPointer(m) => m.value_type_of(pointer, cast_type),
            Self::IsType(m) => m.value_type_of(pointer, cast_type),
            Self::IsNan(m) => m.value_type_of(pointer, cast_type),
            Self::Not(m) => m.value_type_of(pointer, cast_type),
            Self::Regex(m) => m.value_type_of(pointer, cast_type),
        }
    }

    /// Construct a special, which a first scan uses to skip memory.
    ///
    /// It may only skip what can't hold a match, so this is `None` unless
    /// that is certain.
    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> Result<Option<Special>, Error> {
        match self {
            Self::Binary(m) => m.special(pointer, value_type),
            Self::All(m) => m.special(pointer, value_type),
            Self::Any(m) => m.special(pointer, value_type),
            Self::IsPointer(m) => Ok(non_zero_special(&m.expr, pointer, value_type)),
            Self::IsType(..) => Ok(None),
            Self::IsNan(m) => Ok(non_zero_special(&m.expr, pointer, value_type)),
            // NB: a special finds what might match, which says nothing about
            // what doesn't.
            Self::Not(..) => Ok(None),
            Self::Regex(m) => Ok(m.special(pointer, value_type)),
        }
    }

    /// The constant every match holds, if the filter is `value == C` for a
    /// constant `C` of `value_type`.
    ///
    /// The caller decides whether equality pins the stored value down for
    /// the type; for floats it doesn't, since `-0.0 == 0.0`.
    pub fn exact(&self, value_type: Type) -> Option<Value> {
        match self {
            Self::Binary(m) => match m.comparison(value_type)? {
                (FilterOp::Eq, constant) => Some(constant),
                _ => None,
            },
            _ => None,
        }
    }

    /// Construct a special scanner if possible.
    pub fn scanner<P>(
        &self,
        alignment: Option<usize>,
        pointer: &P,
        value_type: Type,
    ) -> Result<Option<Box<dyn Scanner>>, Error>
    where
        P: PointerInfo,
    {
        match self {
            Self::Binary(m) => m.scanner(alignment, pointer, value_type),
            Self::All(m) => Ok(m.scanner::<P>(alignment, value_type)),
            _ => Ok(None),
        }
    }
}

impl fmt::Display for FilterExpr {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Binary(m) => m.fmt(fmt),
            Self::All(m) => m.fmt(fmt),
            Self::Any(m) => m.fmt(fmt),
            Self::IsPointer(m) => m.fmt(fmt),
            Self::IsType(m) => m.fmt(fmt),
            Self::IsNan(m) => m.fmt(fmt),
            Self::Not(m) => m.fmt(fmt),
            Self::Regex(m) => m.fmt(fmt),
        }
    }
}

#[derive(Debug, Clone)]
pub enum TypedFilterExpr<'a> {
    Binary(TypedBinary<'a>),
    All(TypedAll<'a>),
    Any(TypedAny<'a>),
    IsPointer(TypedIsPointer<'a>),
    IsType(TypedIsType<'a>),
    IsNan(TypedIsNan<'a>),
    Not(TypedNot<'a>),
    Regex(TypedRegex<'a>),
}

impl TypedFilterExpr<'_> {
    /// Test the specified memory region.
    pub fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        match self {
            Self::Binary(m) => m.test(initial, last, proxy),
            Self::All(m) => m.test(initial, last, proxy),
            Self::Any(m) => m.test(initial, last, proxy),
            Self::IsPointer(m) => m.test(initial, last, proxy),
            Self::IsType(m) => m.test(initial, last, proxy),
            Self::IsNan(m) => m.test(initial, last, proxy),
            Self::Not(m) => m.test(initial, last, proxy),
            Self::Regex(m) => m.test(initial, last, proxy),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TypedBinary<'a>(FilterOp, TypedValueExpr<'a>, TypedValueExpr<'a>);

impl TypedBinary<'_> {
    fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let Self(op, lhs, rhs) = self;

        let lhs = lhs.eval(initial, last, proxy)?;
        let rhs = rhs.eval(initial, last, proxy)?;

        Ok(compare(*op, &lhs, &rhs))
    }
}

/// Compare two values of the same type.
fn compare(op: FilterOp, lhs: &Value, rhs: &Value) -> Test {
    use self::FilterOp::*;

    macro_rules! binary {
        ($expr_a:expr, $expr_b:expr, $a:ident $op:tt $b:ident) => {
            match ($expr_a, $expr_b) {
                (Value::None, _) => return Test::Undefined,
                (_, Value::None) => return Test::Undefined,
                (Value::Pointer($a), Value::Pointer($b)) => $a $op $b,
                (Value::U8($a), Value::U8($b)) => $a $op $b,
                (Value::I8($a), Value::I8($b)) => $a $op $b,
                (Value::U16($a), Value::U16($b)) => $a $op $b,
                (Value::I16($a), Value::I16($b)) => $a $op $b,
                (Value::U32($a), Value::U32($b)) => $a $op $b,
                (Value::I32($a), Value::I32($b)) => $a $op $b,
                (Value::U64($a), Value::U64($b)) => $a $op $b,
                (Value::I64($a), Value::I64($b)) => $a $op $b,
                (Value::U128($a), Value::U128($b)) => $a $op $b,
                (Value::I128($a), Value::I128($b)) => $a $op $b,
                (Value::F32($a), Value::F32($b)) => $a $op $b,
                (Value::F64($a), Value::F64($b)) => $a $op $b,
                (Value::String($a), Value::String($b)) => $a $op $b,
                (Value::Bytes($a), Value::Bytes($b)) => $a $op $b,
                _ => false,
            }
        };
    }

    // NB: we treat 'none' specially:
    // The only allowed match on none is to compare against something which is strictly not equal to it, like value != none.
    let result = match op {
        Eq => binary!(lhs, rhs, a == b),
        Neq => binary!(lhs, rhs, a != b),
        Lt => binary!(lhs, rhs, a < b),
        Lte => binary!(lhs, rhs, a <= b),
        Gt => binary!(lhs, rhs, a > b),
        Gte => binary!(lhs, rhs, a >= b),
        StartsWith => match (lhs, rhs) {
            (Value::None, _) | (_, Value::None) => return Test::Undefined,
            (Value::String(lhs), Value::String(rhs)) => lhs.starts_with(rhs.as_str()),
            (Value::String(lhs), Value::Bytes(rhs)) => lhs.as_bytes().starts_with(rhs),
            (Value::Bytes(lhs), Value::String(rhs)) => lhs.starts_with(rhs.as_bytes()),
            (Value::Bytes(lhs), Value::Bytes(rhs)) => lhs.starts_with(rhs),
            _ => false,
        },
    };

    result.into()
}

/// Only match values which are exactly equal.
#[derive(Debug, Clone)]
pub struct Binary(FilterOp, ValueExpr, ValueExpr);

impl Binary {
    /// Type check the binary expression.
    pub fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedBinary<'_>, Error> {
        use self::TypeHint::*;

        let Self(op, lhs, rhs) = self;

        let lhs_type = lhs.type_of(
            pointer,
            Explicit(initial_type),
            Explicit(last_type),
            Explicit(value_type),
            TypeHint::NoHint,
        )?;

        let rhs_type = rhs.type_of(
            pointer,
            Explicit(initial_type),
            Explicit(last_type),
            Explicit(value_type),
            TypeHint::NoHint,
        )?;

        let expr_type = solve(op, lhs_type, rhs_type)?
            .ok_or_else(|| Error::from(Message::BinaryTypeInference(Box::new(self.clone()))))?;

        let lhs = lhs.type_check(pointer, initial_type, last_type, value_type, expr_type)?;
        let rhs = rhs.type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedBinary(*op, lhs, rhs))
    }

    fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> Result<TypeHint, Error> {
        use self::TypeHint::*;

        let Binary(op, lhs, rhs) = self;

        let lhs_type = lhs.type_of(pointer, NoHint, NoHint, NoHint, NoHint)?;
        let rhs_type = rhs.type_of(pointer, NoHint, NoHint, NoHint, NoHint)?;
        // NB: both sides are compared as the same type.
        let context = solve(op, lhs_type, rhs_type)?.within(cast_type);

        let lhs = lhs.value_type_of(pointer, context)?;
        let rhs = rhs.value_type_of(pointer, context)?;
        solve(op, lhs, rhs)
    }

    fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> Result<Option<Special>, Error> {
        let self::Binary(op, lhs, rhs) = self;

        if let Some(special) = deref_special(lhs, pointer).or_else(|| deref_special(rhs, pointer)) {
            return Ok(Some(special));
        }

        let non_zero = Special::NonZero(value_type.size());

        let (op, constant) = match self.constant_comparison(pointer, value_type) {
            Ok(Some(comparison)) => comparison,
            Ok(None) => return Ok(None),
            Err(error) if *op == FilterOp::Eq => return Err(error),
            // Nothing compares with a constant the type can't hold.
            Err(..) => return Ok(Some(non_zero)),
        };

        if matches!(op, FilterOp::Eq | FilterOp::StartsWith) {
            match encode_constant(&constant, pointer, value_type) {
                Some(bytes) if !bytes.is_empty() => {
                    return Ok(Some(if bytes.iter().all(|c| *c == 0) {
                        Special::Zero(bytes.len())
                    } else {
                        Special::Bytes(bytes)
                    }));
                }
                _ => (),
            }
        }

        // NB: a string never starts with a zero byte, there it is none.
        if let Type::String(..) = value_type {
            return Ok(Some(non_zero));
        }

        // Zeros can only be skipped if they don't match.
        Ok(match compare(op, &value_type.default_value(), &constant) {
            Test::True => None,
            _ => Some(non_zero),
        })
    }

    /// Recognize a comparison of `value` against a literal, as `value <op>
    /// constant` with the constant as it is when the filter is tested.
    fn constant_comparison(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> Result<Option<(FilterOp, value::Value)>, Error> {
        let self::Binary(op, lhs, rhs) = self;

        // NB: a cast to another type can make different values equal.
        let lhs = without_casts_to(lhs, value_type);
        let rhs = without_casts_to(rhs, value_type);

        let (op, literal) = match (lhs, rhs) {
            (ValueExpr::Value, literal) => (*op, literal),
            (_, ValueExpr::Value) if *op == FilterOp::StartsWith => return Ok(None),
            (literal, ValueExpr::Value) => (op.flip(), literal),
            _ => return Ok(None),
        };

        let constant = match literal {
            ValueExpr::Number { value, .. } => value::Value::from_bigint(value_type, value)?,
            ValueExpr::Decimal { value, .. } => value::Value::from_bigdecimal(value_type, value)?,
            ValueExpr::String { value } => {
                value_type.convert(pointer, value::Value::String(value.clone()))
            }
            ValueExpr::Bytes { value } => {
                value_type.convert(pointer, value::Value::Bytes(value.clone()))
            }
            _ => return Ok(None),
        };

        Ok(Some((op, constant)))
    }

    fn scanner<P>(
        &self,
        alignment: Option<usize>,
        pointer: &P,
        value_type: Type,
    ) -> Result<Option<Box<dyn Scanner>>, Error>
    where
        P: PointerInfo,
    {
        use self::FilterOp::*;

        let constant = match self.0 {
            Eq | Neq => self.constant_comparison(pointer, value_type)?,
            _ => None,
        };

        // NB: the texts which equal a constant can differ in what follows
        // them, and zero is equal to `-0.0`, which isn't zero bytes.
        let exact = constant
            .filter(|_| !matches!(value_type, Type::String(..)))
            .and_then(|(op, constant)| {
                let bytes = encode_constant(&constant, pointer, value_type)?;
                let sized = value_type.size().is_none_or(|size| size == bytes.len());
                (sized && !bytes.is_empty()).then_some((op, bytes))
            });

        if let Some((op, bytes)) = exact {
            let type_size = bytes.len();
            let is_zero = bytes.iter().all(|c| *c == 0);

            match (op, is_zero, alignment) {
                (Neq, true, Some(alignment)) => {
                    return Ok(Some(Box::new(scanner::BytesScanner::<
                        _,
                        <P as PointerInfo>::ByteOrder,
                        _,
                    >::new(
                        scanner::FindNonZero,
                        Aligned(alignment),
                        type_size,
                        value_type,
                    ))));
                }
                (Eq, true, Some(alignment)) => {
                    return Ok(Some(Box::new(scanner::BytesScanner::<
                        _,
                        <P as PointerInfo>::ByteOrder,
                        _,
                    >::new(
                        scanner::FindZero,
                        Aligned(alignment),
                        type_size,
                        value_type,
                    ))));
                }
                (Eq, true, None) => {
                    return Ok(Some(Box::new(scanner::BytesScanner::<
                        _,
                        <P as PointerInfo>::ByteOrder,
                        _,
                    >::new(
                        scanner::FindZero,
                        Unaligned,
                        type_size,
                        value_type,
                    ))));
                }
                (Eq, false, _) => {
                    return Ok(Some(Box::new(scanner::BufferScanner::<
                        <P as PointerInfo>::ByteOrder,
                    >::new(
                        value_type, bytes, alignment
                    ))));
                }
                _ => (),
            }
        }

        if let Some(comparison) = self.comparison(value_type) {
            // NB: only a zero float is left here, which is a range since
            // it's two bit patterns.
            let comparisons = match comparison {
                (Eq, constant) => vec![(Gte, constant.clone()), (Lte, constant)],
                comparison => vec![comparison],
            };

            return Ok(compare_scanner::<<P as PointerInfo>::ByteOrder>(
                &comparisons,
                alignment,
                value_type,
            ));
        }

        Ok(None)
    }

    /// Recognize a comparison of `value` against a constant, as `value <op>
    /// constant` with the constant converted to `value_type`.
    fn comparison(&self, value_type: Type) -> Option<(FilterOp, value::Value)> {
        let self::Binary(op, lhs, rhs) = self;

        let (op, constant) = match (lhs, rhs) {
            (ValueExpr::Value, constant) => (*op, constant),
            (constant, ValueExpr::Value) => (op.flip(), constant),
            _ => return None,
        };

        let constant = match constant {
            ValueExpr::Number { value, type_hint } if type_hint.is_none_or(|t| t == value_type) => {
                value::Value::from_bigint(value_type, value).ok()?
            }
            ValueExpr::Decimal { value, type_hint }
                if type_hint.is_none_or(|t| t == value_type) =>
            {
                value::Value::from_bigdecimal(value_type, value).ok()?
            }
            _ => return None,
        };

        Some((op, constant))
    }
}

/// Strip casts which leave a value of type `ty` as it is.
fn without_casts_to(expr: &ValueExpr, ty: Type) -> &ValueExpr {
    let inner = match expr {
        ValueExpr::Cast { expr, cast_type } if *cast_type == ty => &**expr,
        _ => return expr,
    };

    match inner {
        // NB: a literal of another type is converted, which can round it.
        ValueExpr::Number {
            type_hint: Some(hint),
            ..
        }
        | ValueExpr::Decimal {
            type_hint: Some(hint),
            ..
        } if *hint != ty => expr,
        inner => without_casts_to(inner, ty),
    }
}

/// The bytes every value equal to or starting with `constant` starts with, if
/// there is one such sequence.
fn encode_constant<P>(constant: &Value, pointer: &P, value_type: Type) -> Option<Vec<u8>>
where
    P: PointerInfo,
{
    let mut bytes = Vec::new();

    let encoded = match (constant, value_type) {
        (Value::None, _) => false,
        // NB: encoded by the type scanned, not the process: a 32-bit pointer
        // in a 64-bit process is four bytes.
        (Value::Pointer(address), Type::Pointer(width)) => {
            bytes.resize(width.size(), 0);
            width.encode_pointer::<P::ByteOrder>(&mut bytes, address.0)
        }
        // Other encodings can have several ways to write the same text.
        (Value::String(..), Type::String(encoding)) if !encoding.is_utf8() => false,
        // `-0.0` is equal to zero.
        (Value::F32(value), _) if *value == 0.0 => false,
        (Value::F64(value), _) if *value == 0.0 => false,
        (constant, _) => constant.encode(pointer, &mut bytes),
    };

    encoded.then_some(bytes)
}

/// A special for a test which needs `expr` to be something, if `expr` is what
/// `value` points to: that is none when `value` is null.
fn deref_special(expr: &ValueExpr, pointer: &impl PointerInfo) -> Option<Special> {
    match expr.reduced() {
        ValueExpr::Deref { value } if **value == ValueExpr::Value => {
            Some(Special::NonZero(Some(pointer.width().size())))
        }
        _ => None,
    }
}

/// A special for a test which zero, null and none all fail.
fn non_zero_special(
    expr: &ValueExpr,
    pointer: &impl PointerInfo,
    value_type: Type,
) -> Option<Special> {
    match expr.reduced() {
        ValueExpr::Value => Some(Special::NonZero(value_type.size())),
        _ => deref_special(expr, pointer),
    }
}

/// Build a [`scanner::CompareScanner`] for `value` satisfying every
/// comparison, if `value_type` is a primitive it supports.
fn compare_scanner<B>(
    comparisons: &[(FilterOp, value::Value)],
    alignment: Option<usize>,
    value_type: Type,
) -> Option<Box<dyn Scanner>>
where
    B: byteorder::ByteOrder + 'static,
{
    use crate::PointerWidth;
    use scanner::{Pointer32, Pointer64};
    use std::convert::TryFrom as _;

    macro_rules! build {
        ($ty:ty, $pat:pat => $value:expr) => {{
            let mut typed = Vec::with_capacity(comparisons.len());

            for (op, constant) in comparisons {
                let constant: $ty = match constant {
                    $pat => $value,
                    _ => return None,
                };

                typed.push((*op, constant));
            }

            build_compare_scanner::<B, $ty>(&typed, alignment)
        }};
    }

    // NB: pointers are compared as integers of the pointer's width.
    match value_type {
        Type::U8 => build!(u8, value::Value::U8(v) => *v),
        Type::I8 => build!(i8, value::Value::I8(v) => *v),
        Type::U16 => build!(u16, value::Value::U16(v) => *v),
        Type::I16 => build!(i16, value::Value::I16(v) => *v),
        Type::U32 => build!(u32, value::Value::U32(v) => *v),
        Type::I32 => build!(i32, value::Value::I32(v) => *v),
        Type::U64 => build!(u64, value::Value::U64(v) => *v),
        Type::I64 => build!(i64, value::Value::I64(v) => *v),
        Type::U128 => build!(u128, value::Value::U128(v) => *v),
        Type::I128 => build!(i128, value::Value::I128(v) => *v),
        Type::F32 => build!(f32, value::Value::F32(v) => *v),
        Type::F64 => build!(f64, value::Value::F64(v) => *v),
        Type::Pointer(PointerWidth::Pointer32) => {
            build!(Pointer32, value::Value::Pointer(v) => Pointer32(u32::try_from(v.0).ok()?))
        }
        Type::Pointer(PointerWidth::Pointer64) => {
            build!(Pointer64, value::Value::Pointer(v) => Pointer64(v.0))
        }
        _ => None,
    }
}

fn build_compare_scanner<B, T>(
    comparisons: &[(FilterOp, T)],
    alignment: Option<usize>,
) -> Option<Box<dyn Scanner>>
where
    B: byteorder::ByteOrder + 'static,
    T: scanner::Primitive,
{
    use self::FilterOp::*;
    use std::ops::Bound::*;

    if comparisons.is_empty() {
        return None;
    }

    // NB: a constant which isn't equal to itself (NaN) can't be put in an
    // interval.
    if comparisons.iter().any(|(_, c)| c.partial_cmp(c).is_none()) {
        return None;
    }

    if let [(Neq, constant)] = comparisons {
        return Some(Box::new(scanner::CompareScanner::<B, T, _>::new(
            scanner::NotEqual(*constant),
            alignment,
        )));
    }

    let mut interval = scanner::Interval {
        lower: Unbounded,
        upper: Unbounded,
    };

    for (op, constant) in comparisons {
        match op {
            Lt => interval.narrow_upper(Excluded(*constant)),
            Lte => interval.narrow_upper(Included(*constant)),
            Gt => interval.narrow_lower(Excluded(*constant)),
            Gte => interval.narrow_lower(Included(*constant)),
            _ => return None,
        }
    }

    Some(Box::new(scanner::CompareScanner::<B, T, _>::new(
        interval, alignment,
    )))
}

impl fmt::Display for Binary {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "{1} {0} {2}", self.0, self.1, self.2)
    }
}

/// Only matches when all nested filters match.
#[derive(Debug, Clone)]
pub struct TypedAll<'a>(Vec<TypedFilterExpr<'a>>);

impl TypedAll<'_> {
    fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let mut result = Test::True;

        for m in &self.0 {
            match m.test(initial, last, proxy)? {
                Test::False => return Ok(Test::False),
                Test::Undefined => result = Test::Undefined,
                Test::True => (),
            }
        }

        Ok(result)
    }
}

/// Only matches when all nested filters match.
#[derive(Debug, Clone)]
pub struct All(Vec<FilterExpr>);

impl All {
    pub fn new(filters: impl IntoIterator<Item = FilterExpr>) -> Self {
        All(filters.into_iter().collect())
    }

    /// Type check the all expression.
    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedAll<'_>, Error> {
        let mut all = Vec::new();

        for m in &self.0 {
            all.push(m.type_check(pointer, initial_type, last_type, value_type)?);
        }

        Ok(TypedAll(all))
    }

    fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> Result<TypeHint, Error> {
        collection_value_type_of(self, pointer, &self.0, cast_type)
    }

    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> Result<Option<Special>, Error> {
        let mut all = Vec::new();

        for e in &self.0 {
            if let Some(special) = e.special(pointer, value_type)? {
                all.push(special);
            }
        }

        if all.len() > 1 {
            return Ok(Some(Special::All(all)));
        }

        Ok(all.into_iter().next())
    }

    /// Construct a scanner for a conjunction of comparisons of `value`
    /// against constants, like `value >= 10 and value < 20`.
    fn scanner<P>(&self, alignment: Option<usize>, value_type: Type) -> Option<Box<dyn Scanner>>
    where
        P: PointerInfo,
    {
        let mut comparisons = Vec::with_capacity(self.0.len());

        for e in &self.0 {
            match e {
                FilterExpr::Binary(binary) => comparisons.push(binary.comparison(value_type)?),
                _ => return None,
            }
        }

        compare_scanner::<<P as PointerInfo>::ByteOrder>(&comparisons, alignment, value_type)
    }
}

impl fmt::Display for All {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut it = self.0.iter().peekable();

        while let Some(p) = it.next() {
            fmt::Display::fmt(p, fmt)?;

            if it.peek().is_some() {
                write!(fmt, " and ")?;
            }
        }

        Ok(())
    }
}

/// Only matches when any nested filter match.
#[derive(Debug, Clone)]
pub struct TypedAny<'a>(Vec<TypedFilterExpr<'a>>);

impl TypedAny<'_> {
    fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let mut result = Test::False;

        for m in &self.0 {
            match m.test(initial, last, proxy)? {
                Test::True => return Ok(Test::True),
                Test::Undefined => result = Test::Undefined,
                Test::False => (),
            }
        }

        Ok(result)
    }
}

/// Only matches when any nested filter match.
#[derive(Debug, Clone)]
pub struct Any(Vec<FilterExpr>);

impl Any {
    pub fn new(filters: impl IntoIterator<Item = FilterExpr>) -> Self {
        Any(filters.into_iter().collect())
    }

    /// Type check the all expression.
    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedAny<'_>, Error> {
        let mut any = Vec::new();

        for m in &self.0 {
            any.push(m.type_check(pointer, initial_type, last_type, value_type)?);
        }

        Ok(TypedAny(any))
    }

    fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> Result<TypeHint, Error> {
        collection_value_type_of(self, pointer, &self.0, cast_type)
    }

    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> Result<Option<Special>, Error> {
        let mut any = Vec::new();

        for e in &self.0 {
            match e.special(pointer, value_type)? {
                Some(special) => any.push(special),
                None => return Ok(None),
            }
        }

        if any.len() > 1 {
            return Ok(Some(Special::Any(any)));
        }

        Ok(any.into_iter().next())
    }
}

impl fmt::Display for Any {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut it = self.0.iter().peekable();

        while let Some(p) = it.next() {
            write!(fmt, "{}", p)?;

            if it.peek().is_some() {
                write!(fmt, " or ")?;
            }
        }

        Ok(())
    }
}

#[derive(Debug, Clone)]
pub struct TypedIsPointer<'a> {
    expr: TypedValueExpr<'a>,
    /// Sorted memory regions.
    memory_regions: &'a [MemoryInformation],
}

impl TypedIsPointer<'_> {
    pub fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let value = self.expr.eval(initial, last, proxy)?;

        let address = match value {
            Value::Pointer(address) => address,
            _ => return Ok(Test::False),
        };

        if address.is_null() {
            return Ok(Test::False);
        }

        Ok(
            AddressRange::find_in_range(self.memory_regions, |m| &m.range, address)
                .is_some()
                .into(),
        )
    }
}

#[derive(Debug, Clone)]
pub struct IsPointer {
    expr: ValueExpr,
    /// Sorted memory regions.
    memory_regions: Vec<MemoryInformation>,
}

impl IsPointer {
    pub fn new(expr: ValueExpr, process: &impl ProcessInfo) -> Result<Self, Error> {
        use crate::utils::IteratorExtension;

        let mut memory_regions = process
            .virtual_memory_regions()
            .only_relevant()
            .collect::<Result<Vec<_>, _>>()
            .map_err(ProcessError::from)
            .context(Message::MemoryRegions)?;

        memory_regions.sort_by_key(|m| m.range.base);

        Ok(Self {
            expr,
            memory_regions,
        })
    }

    /// Type check the all expression.
    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedIsPointer<'_>, Error> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::from(Message::TypeInference(Box::new(self.expr.clone()))))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsPointer {
            expr,
            memory_regions: &self.memory_regions[..],
        })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> Result<TypeHint, Error> {
        self.expr
            .value_type_of(pointer, TypeHint::Explicit(pointer.width().into_type()))
    }
}

impl fmt::Display for IsPointer {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "is pointer")
    }
}

#[derive(Debug, Clone)]
pub struct TypedIsType<'a> {
    expr: TypedValueExpr<'a>,
    ty: Type,
}

impl TypedIsType<'_> {
    fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let value = self.expr.eval(initial, last, proxy)?;

        if value.is_none() && self.ty != Type::None {
            return Ok(Test::Undefined);
        }

        Ok(value.is(self.ty).into())
    }
}

#[derive(Debug, Clone)]
pub struct IsType {
    expr: ValueExpr,
    ty: Type,
}

impl IsType {
    pub fn new(expr: ValueExpr, ty: Type) -> Result<Self, Error> {
        Ok(Self { expr, ty })
    }

    pub fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedIsType<'_>, Error> {
        let Self { expr, ty } = self;

        let expr_type = expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::from(Message::TypeInference(Box::new(expr.clone()))))?;

        let expr = expr.type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsType { expr, ty: *ty })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> Result<TypeHint, Error> {
        let context = match self.ty {
            // NB: says nothing about the type of what isn't none.
            Type::None => TypeHint::NoHint,
            ty => TypeHint::Explicit(ty),
        };

        self.expr.value_type_of(pointer, context)
    }
}

impl fmt::Display for IsType {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "is {}", self.ty)
    }
}

#[derive(Debug, Clone)]
pub struct TypedIsNan<'a> {
    expr: TypedValueExpr<'a>,
}

impl TypedIsNan<'_> {
    pub fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let value = self.expr.eval(initial, last, proxy)?;

        let value = match value {
            Value::F32(value) => value.is_nan(),
            Value::F64(value) => value.is_nan(),
            _ => false,
        };

        Ok(value.into())
    }
}

#[derive(Debug, Clone)]
pub struct IsNan {
    expr: ValueExpr,
}

impl IsNan {
    pub fn new(expr: ValueExpr) -> Result<Self, Error> {
        Ok(Self { expr })
    }

    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedIsNan<'_>, Error> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::from(Message::TypeInference(Box::new(self.expr.clone()))))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsNan { expr })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> Result<TypeHint, Error> {
        self.expr
            .value_type_of(pointer, TypeHint::Implicit(Type::F32))
    }
}

impl fmt::Display for IsNan {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "is nan")
    }
}

#[derive(Debug, Clone)]
pub struct TypedNot<'a> {
    filter: Box<TypedFilterExpr<'a>>,
}

impl TypedNot<'_> {
    fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        Ok(self.filter.test(initial, last, proxy)?.invert())
    }
}

#[derive(Debug, Clone)]
pub struct Not {
    filter: Box<FilterExpr>,
}

impl Not {
    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedNot<'_>, Error> {
        let filter = self
            .filter
            .type_check(pointer, initial_type, last_type, value_type)?;

        Ok(TypedNot {
            filter: Box::new(filter),
        })
    }

    fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> Result<TypeHint, Error> {
        self.filter.value_type_of(pointer, cast_type)
    }
}

impl fmt::Display for Not {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &*self.filter {
            FilterExpr::IsPointer(..) => write!(fmt, "is not pointer"),
            FilterExpr::IsType(is_type) => write!(fmt, "is not {}", is_type.ty),
            FilterExpr::IsNan(..) => write!(fmt, "is not nan"),
            FilterExpr::Regex(regex) => regex.fmt_with("!~", fmt),
            other => write!(fmt, "not {}", other),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TypedRegex<'a> {
    expr: TypedValueExpr<'a>,
    regex: &'a regex::bytes::Regex,
}

impl TypedRegex<'_> {
    pub fn test(
        &self,
        initial: ValueRef<'_>,
        last: ValueRef<'_>,
        proxy: &mut impl Proxy,
    ) -> Result<Test, Error> {
        let value = self.expr.eval(initial, last, proxy)?;

        let bytes = match &value {
            Value::Bytes(bytes) => &bytes[..],
            Value::String(s, ..) => s.as_bytes(),
            Value::None => return Ok(Test::Undefined),
            _ => return Ok(Test::False),
        };

        Ok(self.regex.is_match(bytes).into())
    }
}

#[derive(Debug, Clone)]
pub struct Regex {
    expr: ValueExpr,
    regex: regex::bytes::Regex,
}

impl Regex {
    pub fn new(expr: ValueExpr, regex: regex::bytes::Regex) -> Self {
        Self { expr, regex }
    }

    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> Result<TypedRegex<'_>, Error> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::from(Message::TypeInference(Box::new(self.expr.clone()))))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedRegex {
            expr,
            regex: &self.regex,
        })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> Result<TypeHint, Error> {
        self.expr.value_type_of(
            pointer,
            TypeHint::Implicit(Type::String(Default::default())),
        )
    }

    fn special(&self, pointer: &impl PointerInfo, value_type: Type) -> Option<Special> {
        if !matches!(without_casts_to(&self.expr, value_type), ValueExpr::Value) {
            return deref_special(&self.expr, pointer);
        }

        match value_type {
            Type::String(encoding) if encoding.is_utf8() => {
                Special::text_regex(self.regex.as_str()).or(Some(Special::NonZero(None)))
            }
            Type::String(..) => Some(Special::NonZero(None)),
            Type::Bytes(Some(size)) => Special::bytes_regex(self.regex.as_str(), size),
            _ => None,
        }
    }

    fn fmt_with(&self, op: &str, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            fmt,
            "{} {} {}",
            self.expr,
            op,
            EscapeString(self.regex.as_str())
        )
    }
}

impl fmt::Display for Regex {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_with("~", fmt)
    }
}

/// Helper to figure out the value type of a collection of expressions.
fn collection_value_type_of(
    expr: &impl fmt::Display,
    pointer: &impl PointerInfo,
    exprs: &[FilterExpr],
    cast_type: TypeHint,
) -> Result<TypeHint, Error> {
    use self::TypeHint::*;

    let mut explicit = NoHint;
    let mut implicits = Vec::new();

    for v in exprs {
        match v.value_type_of(pointer, cast_type)? {
            NoHint => (),
            hint @ Implicit(..) => implicits.push(hint),
            hint => explicit = solve_value(explicit, hint, expr)?,
        }
    }

    if let Explicit(..) = explicit {
        return Ok(explicit);
    }

    implicits
        .into_iter()
        .try_fold(NoHint, |a, b| solve_value(a, b, expr))
}

/// Solve two types of `value` found in `expr`.
fn solve_value(a: TypeHint, b: TypeHint, expr: &impl fmt::Display) -> Result<TypeHint, Error> {
    let (a, b) = match (a.solve(b), a.option(), b.option()) {
        (Err(e), ..) => e.types(),
        (Ok(TypeHint::NoHint), Some(a), Some(b)) => (a, b),
        (Ok(hint), ..) => return Ok(hint),
    };

    Err(Error::from(Message::ConflictingValueTypes(Box::new((
        a,
        b,
        expr.to_string().into(),
    )))))
}

#[cfg(test)]
mod tests {
    use super::{ast::FilterExpr as F, parser, FilterOp, Special};
    use crate::{
        process::MemoryInformation, value_expr::ast::ValueExpr as V, Address, PointerInfo,
        PointerWidth, ProcessInfo, Type,
    };

    struct FakeProcess {
        pointer_width: PointerWidth,
    }

    impl FakeProcess {
        pub fn new() -> Self {
            Self {
                pointer_width: PointerWidth::Pointer64,
            }
        }
    }

    impl PointerInfo for FakeProcess {
        type ByteOrder = byteorder::NativeEndian;

        fn width(&self) -> PointerWidth {
            self.pointer_width
        }
    }

    impl ProcessInfo for FakeProcess {
        type Process = FakeProcess;
        type ByteOrder = byteorder::NativeEndian;
        type PointerInfo = PointerWidth;

        fn process(&self) -> &Self::Process {
            self
        }

        fn pointer_info(&self) -> &Self::PointerInfo {
            &self.pointer_width
        }

        fn virtual_query(&self, _: Address) -> anyhow::Result<Option<MemoryInformation>> {
            Ok(None)
        }
    }

    macro_rules! test {
        ($s:expr, expr = $expr:expr $(, special = ($special:pat, $value_type:expr))?) => {{
            let e = parse($s)?;
            assert_eq!($expr, e);
            $(
                let process = FakeProcess::new();
                let e = e.into_filter(&process)?;
                let special = e.special(&process, $value_type)?;

                match special {
                    $special  => (),
                    special => {
                        panic!("special doesn't match: {:?} != {} (expected)", special, stringify!($special));
                    }
                }
            )?
        }};
    }

    fn parse(input: &str) -> anyhow::Result<F> {
        Ok(parser::parse_filter(input)?)
    }

    /// `and` and `or` don't depend on the order of their operands when one
    /// of them is undefined.
    #[test]
    fn test_undefined_operands() -> anyhow::Result<()> {
        use crate::{BufferProxy, ProcessHandle, Test, ValueRef};
        use anyhow::Context as _;

        let handle = ProcessHandle::open(std::process::id())?.context("own process")?;
        let data = 1u32.to_ne_bytes();

        // `last` is none in these tests, so comparing with it is undefined.
        let operands = [
            ("value == 1", Some(true)),
            ("value == 2", Some(false)),
            ("last == 1", None),
        ];

        // NB: filter text has no `not` for a group, so negate the parsed tree.
        let test = |filter: &str, negate: bool| -> anyhow::Result<Option<bool>> {
            let mut expr = parse(filter)?;

            if negate {
                expr = F::Not(Box::new(expr));
            }

            let expr = expr.into_filter(&handle)?;
            let typed = expr.type_check(&handle, Type::U32, Type::U32, Type::U32)?;
            let mut proxy = BufferProxy::new(Address::new(0x1000), &data, &handle);

            Ok(
                match typed.test(ValueRef::None, ValueRef::None, &mut proxy)? {
                    Test::True => Some(true),
                    Test::False => Some(false),
                    Test::Undefined => None,
                },
            )
        };

        for (a, x) in operands {
            for (b, y) in operands {
                let or = match (x, y) {
                    (Some(true), _) | (_, Some(true)) => Some(true),
                    (Some(false), Some(false)) => Some(false),
                    _ => None,
                };

                let and = match (x, y) {
                    (Some(false), _) | (_, Some(false)) => Some(false),
                    (Some(true), Some(true)) => Some(true),
                    _ => None,
                };

                for (op, expected) in [("or", or), ("and", and)] {
                    let filter = format!("{a} {op} {b}");
                    assert_eq!(expected, test(&filter, false)?, "{filter}");
                    assert_eq!(expected.map(|v| !v), test(&filter, true)?, "not ({filter})");
                }
            }
        }

        Ok(())
    }

    #[test]
    fn test_basic_parsing() -> anyhow::Result<()> {
        let a = parser::parse_filter("value == 1")?;
        let b = parser::parse_filter("value == 1 and value == 2")?;
        let c = parser::parse_filter("value == 1 and value == 2 or value == 3")?;

        dbg!(a);
        dbg!(b);
        dbg!(c);

        Ok(())
    }

    #[test]
    fn test_equality() -> anyhow::Result<()> {
        use self::FilterOp::*;
        test! {
            "value == 42",
            expr = F::Binary(Eq, V::Value, V::Number(42.into(), None)),
            special = (Some(Special::Bytes(..)), Type::U32)
        };
        test! {
            "value != 0",
            expr = F::Binary(Neq, V::Value, V::Number(0.into(), None)),
            special = (Some(Special::NonZero(..)), Type::U32)
        };
        test! {
            "value < 0",
            expr = F::Binary(Lt, V::Value, V::Number(0.into(), None)),
            special = (Some(Special::NonZero(..)), Type::U32)
        };
        test! {
            "value > 0",
            expr = F::Binary(Gt, V::Value, V::Number(0.into(), None)),
            special = (Some(Special::NonZero(..)), Type::U32)
        };
        test! {
            "value >= 1",
            expr = F::Binary(Gte, V::Value, V::Number(1.into(), None)),
            special = (Some(Special::NonZero(..)), Type::U32)
        };
        test! {
            "value <= -1",
            expr = F::Binary(Lte, V::Value, V::Number((-1).into(), None)),
            special = (Some(Special::NonZero(..)), Type::U32)
        };
        test! {
            "value <= 0",
            expr = F::Binary(Lte, V::Value, V::Number(0.into(), None)),
            special = (None, Type::U32)
        };
        Ok(())
    }

    #[test]
    fn test_regex() -> anyhow::Result<()> {
        test! {
            "value ~ \"foobar\"",
            expr = F::Regex(V::Value, V::String("foobar".into())),
            special = (Some(Special::Regex(..)), Type::String(Default::default()))
        };
        test! {
            "value ~ \"^foobar\"",
            expr = F::Regex(V::Value, V::String("^foobar".into())),
            special = (Some(Special::Regex(..)), Type::String(Default::default()))
        };
        test! {
            "value ~ \"^foobar\\\\$\"",
            expr = F::Regex(V::Value, V::String("^foobar\\$".into())),
            special = (Some(Special::Regex(..)), Type::String(Default::default()))
        };
        test! {
            "value !~ \"foobar\"",
            expr = F::Not(Box::new(F::Regex(V::Value, V::String("foobar".into())))),
            special = (None, Type::String(Default::default()))
        };
        Ok(())
    }

    /// Only casts which change nothing are seen through.
    #[test]
    fn test_special_casts() -> anyhow::Result<()> {
        for (filter, exact) in [
            ("value as f32 == 1.5", true),
            ("value == 1.5f32 as f32", true),
            ("value == 1.5f64 as f32", false),
            ("value as f64 == 1.5", false),
        ] {
            let process = FakeProcess::new();
            let expr = parse(filter)?.into_filter(&process)?;
            let special = expr.special(&process, Type::F32)?;
            assert_eq!(exact, special.is_some(), "{filter}: {special:?}");
        }

        Ok(())
    }

    /// A regular expression is displayed as it is written in a filter.
    #[test]
    fn test_regex_display() -> anyhow::Result<()> {
        for filter in [
            r#"value ~ "^foo\\bar\"\\d+$""#,
            r#"value !~ "(?i)foo""#,
            r#"*((&value) + (16)) as string ~ "wind""#,
            r#"*(value as u64) as string !~ "wind""#,
            r#"value == 908 and value as string ~ "wind""#,
        ] {
            let expr = parse(filter)?.into_filter(&FakeProcess::new())?;
            // NB: the encoding of a string is displayed.
            assert_eq!(filter, expr.to_string().replace("/UTF-8", ""));
            assert_eq!(parse(filter)?, parse(&expr.to_string())?);
        }

        Ok(())
    }

    fn searched(filter: &str) -> anyhow::Result<Option<Type>> {
        use crate::TypeHint;

        let process = FakeProcess::new();
        let expr = parse(filter)?.into_filter(&process)?;
        Ok(expr.value_type_of(&process, TypeHint::NoHint)?.option())
    }

    /// The type a first scan searches for, whichever side of a comparison and
    /// of `and` each operand is on.
    #[test]
    fn test_searched_type() -> anyhow::Result<()> {
        let pointer = Type::Pointer(PointerWidth::Pointer64);

        for (filter, expected) in [
            ("value == 5", Some(Type::U32)),
            ("value - 1 == 5", Some(Type::U32)),
            ("5 == value - 1", Some(Type::U32)),
            // A stated type goes before that of a bare number.
            ("value - 1 == 5u64", Some(Type::U64)),
            ("5u64 == value - 1", Some(Type::U64)),
            ("1 - value == 5u64", Some(Type::U64)),
            ("value - 1u64 == 5", Some(Type::U64)),
            ("value * 2 - 1 == 5u64", Some(Type::U64)),
            ("value - 1 == 5 as u64", Some(Type::U64)),
            ("(value - 1) as u64 == 5", Some(Type::U64)),
            ("(value - 1u32) as u64 == 5u64", Some(Type::U32)),
            ("value == 1 and value == 5u64", Some(Type::U64)),
            ("value == 5u64 and value == 1", Some(Type::U64)),
            // Decimals go before whole numbers.
            ("value - 1 == 5.5", Some(Type::F32)),
            ("5.5 == value - 1", Some(Type::F32)),
            ("value * 2 - 1.5 == 5", Some(Type::F32)),
            ("value > 1 and value < 5.5", Some(Type::F32)),
            ("value < 5.5 and value > 1", Some(Type::F32)),
            // What is dereferenced is a pointer.
            ("*value == 5", Some(pointer)),
            ("*(value + 4) == 5", Some(pointer)),
            ("5 == *(4 + value)", Some(pointer)),
            ("*(value + 4u32) == 5u64", Some(pointer)),
            ("*(*(value + 4) + 8) as i32 == 5", Some(pointer)),
            ("&*(value + 4) == 5", Some(pointer)),
            ("*(value as u64) == 5", Some(Type::U64)),
            ("value == *value", Some(pointer)),
            ("value == 1 and *value == 5", Some(pointer)),
            ("value == *(&value + 8) as u64", Some(Type::U64)),
            ("*(&value + 8) as f64 == 5", None),
            // `none` is not a type to search for.
            ("value is none", None),
            ("value is not none", None),
            ("value as none == 5", None),
            ("value is not none and value == 5u64", Some(Type::U64)),
            ("value == 5u64 and value is not none", Some(Type::U64)),
            ("value is none or value == 5", Some(Type::U32)),
            ("*value as i32 is not none", Some(pointer)),
            ("value is i32", Some(Type::I32)),
            ("value == last", None),
            ("helth == 5", None),
        ] {
            let actual = searched(filter).map_err(|e| e.context(filter.to_string()))?;
            assert_eq!(expected, actual, "{filter}");
        }

        Ok(())
    }

    #[test]
    fn test_conflicting_types() {
        for (filter, types) in [
            ("value == 1u32 and value == 1u64", ["u32", "u64"]),
            ("value == 1u64 or value == 1u32", ["u32", "u64"]),
            ("value - 1u32 == 5u64", ["u32", "u64"]),
            ("5u64 == value - 1u32", ["u32", "u64"]),
            ("value - 1u32 - 1u64 == 5", ["u32", "u64"]),
            ("value is i32 or value is f32", ["i32", "f32"]),
            ("value is pointer and value == 5u64", ["pointer", "u64"]),
            ("value == 5u64 and *value == 5", ["pointer", "u64"]),
            ("value == \"a\" or value == 5", ["string", "u32"]),
            ("value == 5 or value == \"a\"", ["string", "u32"]),
        ] {
            let error = match searched(filter) {
                Ok(ty) => panic!("{}: {:?}", filter, ty),
                Err(error) => error.to_string(),
            };

            for ty in types {
                assert!(error.contains(ty), "{}: {}", filter, error);
            }
        }
    }
}
