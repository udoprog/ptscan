use crate::Type;

#[derive(Clone, because::Error)]
pub struct TypeSolveError {
    message: Conflict,
}

#[derive(Clone, because::Message)]
#[message("conflicting types {0} and {1}")]
struct Conflict(Type, Type);

impl TypeSolveError {
    /// The two types which conflict.
    pub fn types(&self) -> (Type, Type) {
        let Conflict(lhs, rhs) = self.message;
        (lhs, rhs)
    }
}

#[derive(Debug, Clone, Copy)]
pub enum TypeHint {
    NoHint,
    Implicit(Type),
    Explicit(Type),
}

impl TypeHint {
    /// Either extract the value or generate an error type.
    pub fn ok_or_else<T, E>(self, fallback: T) -> Result<Type, E>
    where
        T: FnOnce() -> E,
    {
        match self {
            Self::NoHint => Err(fallback()),
            Self::Implicit(ty) | Self::Explicit(ty) => Ok(ty),
        }
    }

    /// Convert hint into an implicit hint.
    pub fn into_implicit(self) -> Self {
        match self {
            Self::Explicit(ty) | Self::Implicit(ty) => Self::Implicit(ty),
            Self::NoHint => Self::NoHint,
        }
    }

    /// Make into an Option.
    pub fn option(self) -> Option<Type> {
        match self {
            Self::NoHint => None,
            Self::Implicit(ty) | Self::Explicit(ty) => Some(ty),
        }
    }

    /// Unwrap into a default type if this is NoHint.
    pub fn unwrap_or(self, fallback: TypeHint) -> TypeHint {
        match self {
            Self::NoHint => fallback,
            other => other,
        }
    }

    pub fn or_implicit(self, ty: Type) -> TypeHint {
        match self {
            Self::NoHint => Self::Implicit(ty),
            other => other,
        }
    }

    /// Try to solve two type hints into one.
    pub fn solve(self, other: TypeHint) -> Result<TypeHint, TypeSolveError> {
        Ok(match (self, other) {
            (Self::Explicit(lhs), Self::Explicit(rhs)) => {
                if lhs != rhs {
                    return Err(Conflict(lhs, rhs).into());
                }

                TypeHint::Explicit(lhs)
            }
            // NB: explicit type hint takes precedence.
            (Self::Explicit(ty), _) | (_, Self::Explicit(ty)) => TypeHint::Explicit(ty),
            (Self::Implicit(lhs), Self::Implicit(rhs)) => match (lhs, rhs) {
                (lhs, rhs) if lhs == rhs => TypeHint::Implicit(lhs),
                // NB: a whole number can be a decimal, but not the other way
                // around.
                (Type::U32, Type::F32) | (Type::F32, Type::U32) => TypeHint::Implicit(Type::F32),
                _ => TypeHint::NoHint,
            },
            (hint, Self::NoHint) | (Self::NoHint, hint) => hint,
        })
    }

    /// The type of something which hints at this type itself, and is used
    /// where `context` is expected.
    pub(crate) fn within(self, context: TypeHint) -> TypeHint {
        match (self, context) {
            (Self::Explicit(ty), _) | (_, Self::Explicit(ty)) => Self::Explicit(ty),
            (hint, context) => hint.solve(context).unwrap_or(Self::NoHint),
        }
    }
}
