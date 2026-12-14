use crate::encoding::MAX_STRING_SIZE;
use regex::bytes::Regex;
use regex_syntax::hir::{Hir, HirKind, Look, Repetition};

const ZERO: [u8; 16] = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];

/// test if the given slice contains all zeros.
/// Hopefully this gets vectorized (please check!).
pub(crate) fn is_all_zeros(mut data: &[u8]) -> bool {
    while !data.is_empty() {
        let len = usize::min(data.len(), ZERO.len());

        if data[..len] != ZERO[..len] {
            return false;
        }

        data = &data[len..];
    }

    true
}

/// Find first nonzero byte in a slice.
pub(crate) fn find_first_nonzero(mut data: &[u8]) -> Option<usize> {
    let mut local = 0;

    // quick, constant time checks.
    if data.is_empty() {
        return None;
    }

    if data[0] != 0 {
        return Some(0);
    }

    while !data.is_empty() {
        let len = usize::min(data.len(), ZERO.len());

        if data[..len] != ZERO[..len] {
            break;
        }

        data = &data[len..];
        local += len;
    }

    if data.is_empty() {
        return None;
    }

    let index = data.iter().position(|c| *c != 0)?;

    Some(local + index)
}

#[derive(Debug, Clone)]
pub enum Special {
    Bytes(Vec<u8>),
    Zero(usize),
    NonZero(Option<usize>),
    /// All the inner specials must match.
    All(Vec<Special>),
    /// Any of the inner specials match.
    Any(Vec<Special>),
    /// Special seek for a regular expression.
    Regex(Regex, Extent),
}

/// How far from a match the value holding it can start.
#[derive(Debug, Clone, Copy)]
pub enum Extent {
    /// The value is this many bytes.
    Sized(usize),
    /// The value is text up to a null byte.
    Text,
    /// The value is text up to a null byte, and starts with the match.
    TextStart,
}

/// Rewrite a regular expression to find every match in whatever surrounds
/// it.
///
/// Assertions like `^`, `$` and `\b` depend on where the value starts and
/// ends, which isn't known when searching memory, so they are dropped. Matches
/// are made as short as possible, since only their start is used.
fn relax(hir: &Hir) -> Hir {
    match hir.kind() {
        HirKind::Empty | HirKind::Look(..) => Hir::empty(),
        HirKind::Literal(literal) => Hir::literal(literal.0.clone()),
        HirKind::Class(class) => Hir::class(class.clone()),
        HirKind::Repetition(repetition) => Hir::repetition(Repetition {
            min: repetition.min,
            max: repetition.max,
            greedy: false,
            sub: Box::new(relax(&repetition.sub)),
        }),
        HirKind::Capture(capture) => relax(&capture.sub),
        HirKind::Concat(all) => Hir::concat(all.iter().map(relax).collect()),
        HirKind::Alternation(any) => Hir::alternation(any.iter().map(relax).collect()),
    }
}

/// Parse a regular expression as [`Regex`] does.
fn parse(pattern: &str) -> Option<Hir> {
    regex_syntax::ParserBuilder::new()
        .utf8(false)
        .build()
        .parse(pattern)
        .ok()
}

/// The first place a text holding the byte at `at` can start.
fn text_start(data: &[u8], at: usize) -> usize {
    let start = at.saturating_sub(MAX_STRING_SIZE.saturating_sub(1));

    data.get(start..at)
        .and_then(|data| memchr::memrchr(0, data))
        .map_or(start, |null| start.saturating_add(null).saturating_add(1))
}

impl Special {
    /// Seek for a regular expression in UTF-8 text.
    pub(crate) fn text_regex(pattern: &str) -> Option<Self> {
        let hir = parse(pattern)?;

        let extent = if hir.properties().look_set_prefix().contains(Look::Start) {
            Extent::TextStart
        } else {
            Extent::Text
        };

        let regex = Regex::new(&relax(&hir).to_string()).ok()?;
        Some(Self::Regex(regex, extent))
    }

    /// Seek for a regular expression in values of `size` bytes.
    pub(crate) fn bytes_regex(pattern: &str, size: usize) -> Option<Self> {
        let regex = Regex::new(&relax(&parse(pattern)?).to_string()).ok()?;
        Some(Self::Regex(regex, Extent::Sized(size)))
    }

    /// How many bytes before an offset found by [`Special::test`] a value
    /// containing that byte can start.
    ///
    /// A non-zero special finds the first non-zero byte, which is anywhere in
    /// the value.
    pub fn lookbehind(&self) -> usize {
        match *self {
            Self::NonZero(Some(width)) | Self::Regex(_, Extent::Sized(width)) => {
                width.saturating_sub(1)
            }
            Self::All(ref inner) | Self::Any(ref inner) => {
                inner.iter().map(Self::lookbehind).max().unwrap_or_default()
            }
            _ => 0,
        }
    }

    pub fn test(&self, mut data: &[u8]) -> Option<usize> {
        match *self {
            Self::All(ref all) => all.iter().flat_map(|s| s.test(data)).max(),
            Self::Any(ref any) => any.iter().flat_map(|s| s.test(data)).min(),
            Self::Bytes(ref bytes) => {
                if bytes.is_empty() {
                    return None;
                }

                let first = bytes[0];
                let mut local = 0usize;

                while !data.is_empty() {
                    let index = match memchr::memchr(first, data) {
                        Some(index) => index,
                        None => {
                            return None;
                        }
                    };

                    data = &data[index..];
                    let len = usize::min(data.len(), bytes.len());

                    if data[..len] == bytes[..len] {
                        return Some(local + index);
                    }

                    local += index + 1;
                    data = &data[1..];
                }

                None
            }
            Self::NonZero(..) => find_first_nonzero(data),
            Self::Zero(width) => {
                if width == 0 {
                    return None;
                }

                let mut local = 0usize;

                while !data.is_empty() {
                    let index = match memchr::memchr(0, data) {
                        Some(index) => index,
                        None => {
                            return Some(local + data.len());
                        }
                    };

                    local += index;
                    data = &data[index..];

                    if data.len() < width {
                        return Some(local);
                    }

                    if is_all_zeros(&data[..width]) {
                        return Some(local);
                    }

                    let offset = match data[..width].iter().position(|c| *c != 0) {
                        Some(offset) => offset,
                        None => width,
                    };

                    local += offset;
                    data = &data[offset..];
                }

                None
            }
            Self::Regex(ref regex, extent) => {
                let found = regex.find(data).map(|m| m.start());

                if let Extent::Sized(..) = extent {
                    return found;
                }

                // A text reaching past the end of the data can match with what
                // isn't seen here.
                let tail = text_start(data, data.len());

                let start = match (found, extent) {
                    (Some(at), Extent::TextStart) => usize::min(at, tail),
                    (Some(at), _) => text_start(data, at),
                    (None, _) => tail,
                };

                // NB: a text never starts with a null byte.
                find_first_nonzero(data.get(start..)?).map(|skip| start.saturating_add(skip))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{find_first_nonzero, is_all_zeros};
    use std::iter;

    #[test]
    fn test_find_first_nonzero() -> anyhow::Result<()> {
        assert_eq!(Some(4), find_first_nonzero(&[0, 0, 0, 0, 5, 0, 0]));
        assert_eq!(
            None,
            find_first_nonzero(&std::iter::repeat_n(0u8, 127).collect::<Vec<_>>())
        );
        let test = std::iter::repeat_n(0u8, 126)
            .chain(iter::once(8))
            .collect::<Vec<_>>();
        assert_eq!(Some(126), find_first_nonzero(&test));
        assert_ne!(0, test[126]);
        Ok(())
    }

    #[test]
    fn test_is_all_zeros() -> anyhow::Result<()> {
        assert!(!is_all_zeros(&[0, 0, 0, 0, 5, 0, 0]));
        assert!(is_all_zeros(
            &std::iter::repeat_n(0u8, 127).collect::<Vec<_>>()
        ));
        let test = std::iter::repeat_n(0u8, 126)
            .chain(iter::once(8))
            .collect::<Vec<_>>();
        assert!(!is_all_zeros(&test));
        Ok(())
    }
}
