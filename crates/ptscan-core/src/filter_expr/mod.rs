use crate::{
    error::Error, process::MemoryInformation, scanner, value, AddressRange, Aligned, PointerInfo,
    ProcessInfo, Proxy, Scanner, Sign, Type, TypeHint, TypeSolveError, TypedValueExpr, Unaligned,
    Value, ValueExpr, ValueRef,
};
use anyhow::bail;
use hashbrown::HashSet;
use std::fmt;

use self::ast::ValueTrait;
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
    pub fn parse(input: &str, process: &impl ProcessInfo) -> anyhow::Result<Self> {
        let expr = parser::parse_filter(input)?;
        expr.into_filter(process)
    }

    pub fn pointer(expr: ValueExpr, process: &impl ProcessInfo) -> anyhow::Result<Self> {
        Ok(Self::IsPointer(IsPointer::new(expr, process)?))
    }

    pub fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> anyhow::Result<TypedFilterExpr<'_>> {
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
    ) -> anyhow::Result<TypeHint> {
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

    /// Construct a special filter.
    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
        match self {
            Self::Binary(m) => m.special(pointer, value_type),
            Self::All(m) => m.special(pointer, value_type),
            Self::Any(m) => m.special(pointer, value_type),
            Self::IsPointer(..) => Ok(Some(Special::NonZero(Some(pointer.width().size())))),
            Self::IsType(..) => Ok(None),
            Self::IsNan(is_nan) => is_nan.special(pointer, value_type),
            Self::Not(m) => m.special(pointer, value_type),
            Self::Regex(m) => m.special(),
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
    ) -> anyhow::Result<Option<Box<dyn Scanner>>>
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
    ) -> anyhow::Result<Test> {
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
    ) -> anyhow::Result<Test> {
        use self::FilterOp::*;

        macro_rules! binary {
            ($expr_a:expr, $expr_b:expr, $a:ident $op:tt $b:ident) => {
                match ($expr_a, $expr_b) {
                    (Value::None, _) => return Ok(Test::Undefined),
                    (_, Value::None) => return Ok(Test::Undefined),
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

        let Self(op, lhs, rhs) = self;

        let lhs = lhs.eval(initial, last, proxy)?;
        let rhs = rhs.eval(initial, last, proxy)?;

        // NB: we treat 'none' specially:
        // The only allowed match on none is to compare against something which is strictly not equal to it, like value != none.
        let result = match op {
            Eq => binary!(lhs, rhs, a == b),
            Neq => binary!(lhs, rhs, a != b),
            Lt => binary!(lhs, rhs, a < b),
            Lte => binary!(lhs, rhs, a <= b),
            Gt => binary!(lhs, rhs, a > b),
            Gte => binary!(lhs, rhs, a >= b),
            StartsWith => match lhs {
                Value::String(lhs) => match rhs {
                    Value::None => return Ok(Test::Undefined),
                    Value::String(rhs) => lhs.starts_with(&rhs),
                    Value::Bytes(rhs) => lhs.as_bytes().starts_with(&rhs),
                    _ => false,
                },
                Value::Bytes(lhs) => match rhs {
                    Value::None => return Ok(Test::Undefined),
                    Value::String(rhs) => lhs.starts_with(rhs.as_bytes()),
                    Value::Bytes(rhs) => lhs.starts_with(&rhs),
                    _ => false,
                },
                Value::None => return Ok(Test::Undefined),
                _ => false,
            },
        };

        Ok(result.into())
    }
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
    ) -> anyhow::Result<TypedBinary<'_>> {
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

        let expr_type = match lhs_type.solve(rhs_type) {
            Ok(expr_type) => expr_type.ok_or_else(|| Error::BinaryTypeInference(self.clone()))?,
            Err(TypeSolveError(lhs, rhs)) => {
                bail!("incompatible types in expression: {} {} {}", lhs, op, rhs)
            }
        };

        let lhs = lhs.type_check(pointer, initial_type, last_type, value_type, expr_type)?;
        let rhs = rhs.type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedBinary(*op, lhs, rhs))
    }

    fn value_type_of(
        &self,
        pointer: &impl PointerInfo,
        cast_type: TypeHint,
    ) -> anyhow::Result<TypeHint> {
        use self::TypeHint::*;

        // comparison including value.
        let Binary(op, lhs, rhs) = self;

        let (lhs, rhs) = match (lhs, rhs) {
            (ValueExpr::Value, rhs) => {
                let lhs = lhs.value_type_of(pointer, cast_type)?;
                let rhs = rhs.type_of(pointer, NoHint, NoHint, cast_type, NoHint)?;
                (lhs, rhs)
            }
            (lhs, ValueExpr::Value) => {
                let lhs = lhs.type_of(pointer, NoHint, NoHint, cast_type, NoHint)?;
                let rhs = rhs.value_type_of(pointer, cast_type)?;
                (lhs, rhs)
            }
            (lhs, rhs) => {
                let lhs = lhs.value_type_of(pointer, cast_type)?;
                let rhs = rhs.value_type_of(pointer, cast_type)?;
                (lhs, rhs)
            }
        };

        // explicit value type
        Ok(match (lhs, rhs) {
            (Explicit(lhs), Explicit(rhs)) => {
                if lhs != rhs {
                    bail!("incompatible value in expression: {} {} {}", lhs, op, rhs)
                }

                Explicit(lhs)
            }
            (result, NoHint) | (NoHint, result) => result,
            _ => NoHint,
        })
    }

    fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
        use self::FilterOp::*;
        use self::Sign::*;
        use self::ValueExpr::*;
        use self::ValueTrait::*;

        let self::Binary(op, lhs, rhs) = self;

        let exact = match (op, lhs.reduced(), rhs.reduced()) {
            (Eq, Number { value, .. }, Value) | (Eq, Value, Number { value, .. }) => {
                Some(value::Value::from_bigint(value_type, value)?)
            }
            (Eq, Decimal { value, .. }, Value) | (Eq, Value, Decimal { value, .. }) => {
                Some(value::Value::from_bigdecimal(value_type, value)?)
            }
            (Eq, String { value }, Value) | (Eq, Value, String { value }) => {
                Some(value::Value::String(value.to_owned()))
            }
            (Eq, Bytes { value }, Value) | (Eq, Value, Bytes { value }) => {
                Some(value::Value::Bytes(value.clone()))
            }
            (StartsWith, Value, String { value }) => Some(value::Value::String(value.to_owned())),
            (StartsWith, Value, Bytes { value }) => Some(value::Value::Bytes(value.clone())),
            _ => None,
        };

        if let Some(value) = exact {
            let width = value.size(pointer).unwrap_or(16);
            let mut buf = Vec::with_capacity(width);

            value.encode(pointer, &mut buf);

            if buf.iter().all(|c| *c == 0) {
                return Ok(Some(Special::Zero(width)));
            } else {
                return Ok(Some(Special::Bytes(buf)));
            }
        }

        // expressions that only matches non-zeroed regions.
        let non_zero = match (op, lhs.traits(), rhs.traits()) {
            // any derefs must be done on a non-zero value.
            (_, (IsDeref, _), _) | (_, _, (IsDeref, _)) => true,
            // value equals something that is non-zero.
            (Eq, (IsValue, _), (NonZero, _)) | (Eq, (NonZero, _), (IsValue, _)) => true,
            // value does not equal to zero.
            (Neq, (IsValue, _), (Zero, _)) | (Neq, (Zero, _), (IsValue, _)) => true,
            // value is greater than non-zero positive.
            (Gte, (IsValue, _), (NonZero, Plus)) => true,
            // value is less than non-zero negative.
            (Lte, (IsValue, _), (NonZero, Minus)) => true,
            // less than zero.
            (Lt, (IsValue, _), (NonZero, Minus)) => true,
            (Lt, (IsValue, _), (Zero, _)) => true,
            // greater than zero.
            (Gt, (IsValue, _), (NonZero, Plus)) => true,
            (Gt, (IsValue, _), (Zero, _)) => true,
            _ => false,
        };

        if non_zero {
            return Ok(Some(Special::NonZero(value_type.size())));
        }

        Ok(None)
    }

    fn scanner<P>(
        &self,
        alignment: Option<usize>,
        pointer: &P,
        value_type: Type,
    ) -> anyhow::Result<Option<Box<dyn Scanner>>>
    where
        P: PointerInfo,
    {
        use self::FilterOp::*;
        use self::ValueExpr::*;

        let self::Binary(op, lhs, rhs) = self;

        let not_equal = match (op, lhs.reduced(), rhs.reduced()) {
            (Neq, Number { value, .. }, Value) | (Neq, Value, Number { value, .. }) => {
                Some(value::Value::from_bigint(value_type, value)?)
            }
            (Neq, Decimal { value, .. }, Value) | (Neq, Value, Decimal { value, .. }) => {
                Some(value::Value::from_bigdecimal(value_type, value)?)
            }
            (Neq, String { value }, Value) | (Neq, Value, String { value }) => {
                Some(value::Value::String(value.to_owned()))
            }
            (Neq, Bytes { value }, Value) | (Neq, Value, Bytes { value }) => {
                Some(value::Value::Bytes(value.clone()))
            }
            _ => None,
        };

        if let Some(value) = not_equal {
            // NB: size the element by the type scanned, not the process: a
            // 32-bit pointer in a 64-bit process is four bytes. And `-0.0`
            // is equal to zero, but isn't zero bytes, so floats are scanned
            // by the generic path.
            let type_size = match value {
                _ if matches!(value_type, Type::F32 | Type::F64) => None,
                value::Value::Pointer(..) => value_type.size(),
                value::Value::F32(..) | value::Value::F64(..) => None,
                ref value => value.size(pointer),
            };

            if let (Some(type_size), Some(alignment)) = (type_size, alignment) {
                let mut buf = Vec::with_capacity(type_size);
                value.encode(pointer, &mut buf);

                if buf.iter().all(|c| *c == 0) {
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
            }
        }

        let equal = match (op, lhs.reduced(), rhs.reduced()) {
            (Eq, Number { value, .. }, Value) | (Eq, Value, Number { value, .. }) => {
                Some(value::Value::from_bigint(value_type, value)?)
            }
            (Eq, Decimal { value, .. }, Value) | (Eq, Value, Decimal { value, .. }) => {
                Some(value::Value::from_bigdecimal(value_type, value)?)
            }
            (Eq, String { value }, Value) | (Eq, Value, String { value }) => {
                Some(value::Value::String(value.to_owned()))
            }
            (Eq, Bytes { value }, Value) | (Eq, Value, Bytes { value }) => {
                Some(value::Value::Bytes(value.clone()))
            }
            _ => None,
        };

        if let Some(value) = equal {
            if let Some(type_size) = value.size(pointer) {
                let mut buffer = Vec::with_capacity(type_size);
                value.encode(pointer, &mut buffer);

                if buffer.iter().all(|c| *c == 0) {
                    if let Some(alignment) = alignment {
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
                    } else {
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
                } else {
                    return Ok(Some(Box::new(scanner::BufferScanner::<
                        <P as PointerInfo>::ByteOrder,
                    >::new(
                        value_type, buffer, alignment
                    ))));
                }
            }
        }

        if let Some(comparison) = self.comparison(value_type) {
            return Ok(compare_scanner::<<P as PointerInfo>::ByteOrder>(
                &[comparison],
                alignment,
                value_type,
            ));
        }

        Ok(None)
    }

    /// Recognize a comparison of `value` against a constant, as `value <op>
    /// constant` with the constant converted to `value_type`.
    fn comparison(&self, value_type: Type) -> Option<(FilterOp, value::Value)> {
        use self::FilterOp::*;

        let self::Binary(op, lhs, rhs) = self;

        let (op, constant) = match (lhs, rhs) {
            (ValueExpr::Value, constant) => (*op, constant),
            (constant, ValueExpr::Value) => {
                let op = match op {
                    Lt => Gt,
                    Lte => Gte,
                    Gt => Lt,
                    Gte => Lte,
                    other => *other,
                };

                (op, constant)
            }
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
    ) -> anyhow::Result<Test> {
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
    ) -> anyhow::Result<TypedAll<'_>> {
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
    ) -> anyhow::Result<TypeHint> {
        collection_value_type_of(self, pointer, &self.0, cast_type)
    }

    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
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
    ) -> anyhow::Result<Test> {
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
    ) -> anyhow::Result<TypedAny<'_>> {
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
    ) -> anyhow::Result<TypeHint> {
        collection_value_type_of(self, pointer, &self.0, cast_type)
    }

    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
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
    ) -> anyhow::Result<Test> {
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
    pub fn new(expr: ValueExpr, process: &impl ProcessInfo) -> anyhow::Result<Self> {
        use crate::utils::IteratorExtension;

        let mut memory_regions = process
            .virtual_memory_regions()
            .only_relevant()
            .collect::<Result<Vec<_>, _>>()?;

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
    ) -> anyhow::Result<TypedIsPointer<'_>> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::TypeInference(self.expr.clone()))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsPointer {
            expr,
            memory_regions: &self.memory_regions[..],
        })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> anyhow::Result<TypeHint> {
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
    ) -> anyhow::Result<Test> {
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
    pub fn new(expr: ValueExpr, ty: Type) -> anyhow::Result<Self> {
        Ok(Self { expr, ty })
    }

    pub fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> anyhow::Result<TypedIsType<'_>> {
        let Self { expr, ty } = self;

        let expr_type = expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::TypeInference(expr.clone()))?;

        let expr = expr.type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsType { expr, ty: *ty })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> anyhow::Result<TypeHint> {
        self.expr
            .value_type_of(pointer, TypeHint::Explicit(self.ty))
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
    ) -> anyhow::Result<Test> {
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
    pub fn new(expr: ValueExpr) -> anyhow::Result<Self> {
        Ok(Self { expr })
    }

    fn type_check(
        &self,
        pointer: &impl PointerInfo,
        initial_type: Type,
        last_type: Type,
        value_type: Type,
    ) -> anyhow::Result<TypedIsNan<'_>> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::TypeInference(self.expr.clone()))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedIsNan { expr })
    }

    pub fn special(
        &self,
        _: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
        Ok(Some(Special::NonZero(value_type.size())))
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> anyhow::Result<TypeHint> {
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
    ) -> anyhow::Result<Test> {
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
    ) -> anyhow::Result<TypedNot<'_>> {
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
    ) -> anyhow::Result<TypeHint> {
        self.filter.value_type_of(pointer, cast_type)
    }

    pub fn special(
        &self,
        pointer: &impl PointerInfo,
        value_type: Type,
    ) -> anyhow::Result<Option<Special>> {
        // erase or fix specializations produced.
        let special = match self.filter.special(pointer, value_type)? {
            Some(special) => special,
            None => return Ok(None),
        };

        Ok(match special {
            Special::Bytes(bytes) => Some(Special::NotBytes(bytes)),
            Special::NotBytes(bytes) => Some(Special::Bytes(bytes)),
            // nb non-exact matches are unfortunately erased.
            // Consider pointer scanning. The specialization looks for non-zero
            // addresses and then check if those point to a valid memory region.
            //
            // To invert this check, we need to check _all_ addresses.
            _ => None,
        })
    }
}

impl fmt::Display for Not {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &*self.filter {
            FilterExpr::IsPointer(..) => write!(fmt, "is not pointer"),
            FilterExpr::IsType(is_type) => write!(fmt, "is not {}", is_type.ty),
            FilterExpr::IsNan(..) => write!(fmt, "is not nan"),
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
    ) -> anyhow::Result<Test> {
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
    ) -> anyhow::Result<TypedRegex<'_>> {
        let expr_type = self
            .expr
            .type_of(
                pointer,
                TypeHint::Explicit(initial_type),
                TypeHint::Explicit(last_type),
                TypeHint::Explicit(value_type),
                TypeHint::NoHint,
            )?
            .ok_or_else(|| Error::TypeInference(self.expr.clone()))?;

        let expr = self
            .expr
            .type_check(pointer, initial_type, last_type, value_type, expr_type)?;

        Ok(TypedRegex {
            expr,
            regex: &self.regex,
        })
    }

    fn value_type_of(&self, pointer: &impl PointerInfo, _: TypeHint) -> anyhow::Result<TypeHint> {
        self.expr.value_type_of(
            pointer,
            TypeHint::Implicit(Type::String(Default::default())),
        )
    }

    pub fn special(&self) -> anyhow::Result<Option<Special>> {
        if !self.regex.as_str().starts_with('^') && !self.regex.as_str().ends_with('$') {
            return Ok(Some(Special::Regex(self.regex.clone())));
        }

        let mut regex = self.regex.as_str();

        if regex.starts_with('^') {
            regex = &regex[1..];
        }

        if regex.ends_with('$') && !regex.ends_with("\\$") {
            regex = &regex[..regex.len() - 1];
        }

        if let Ok(regex) = regex::bytes::Regex::new(regex) {
            return Ok(Some(Special::Regex(regex)));
        }

        match self.expr.reduced() {
            ValueExpr::Value => Ok(Some(Special::NonZero(None))),
            _ => Ok(None),
        }
    }
}

impl fmt::Display for Regex {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "is none")
    }
}

/// Helper to figure out the value type of a collection of expressions.
fn collection_value_type_of(
    expr: &impl fmt::Display,
    pointer: &impl PointerInfo,
    exprs: &[FilterExpr],
    cast_type: TypeHint,
) -> anyhow::Result<TypeHint> {
    use self::TypeHint::*;

    let mut explicits = HashSet::new();
    let mut implicits = HashSet::new();

    for v in exprs {
        match v.value_type_of(pointer, cast_type)? {
            Explicit(ty) => {
                explicits.insert(ty);
            }
            Implicit(ty) => {
                implicits.insert(ty);
            }
            _ => (),
        }
    }

    if explicits.len() > 2 {
        bail!(
            "found multiple conflicting explicit types {:?} in expression: {}",
            explicits,
            expr
        );
    }

    if let Some(ty) = explicits.into_iter().next() {
        return Ok(Explicit(ty));
    }

    if implicits.len() > 2 {
        bail!(
            "found multiple conflicting implicit types {:?} in expression: {}",
            implicits,
            expr
        );
    }

    if let Some(ty) = implicits.into_iter().next() {
        return Ok(Implicit(ty));
    }

    Ok(NoHint)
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
}
