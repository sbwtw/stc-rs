use std::{
    borrow::{Borrow, Cow},
    cmp, fmt, hash,
    rc::Rc,
};

pub enum TokStr<'a> {
    Borrowed(&'a str),
    Shared(Rc<String>),
}

impl<'a> From<Cow<'a, str>> for TokStr<'a> {
    #[inline]
    fn from(s: Cow<'a, str>) -> Self {
        match s {
            Cow::Borrowed(s) => TokStr::from(s),
            Cow::Owned(s) => TokStr::from(s),
        }
    }
}

impl<'a> From<String> for TokStr<'a> {
    #[inline]
    fn from(s: String) -> Self {
        TokStr::Shared(Rc::new(s))
    }
}

impl<'a> From<&'a str> for TokStr<'a> {
    #[inline]
    fn from(s: &'a str) -> Self {
        TokStr::Borrowed(s)
    }
}

impl<'a> AsRef<str> for TokStr<'a> {
    #[inline]
    fn as_ref(&self) -> &str {
        match self {
            TokStr::Borrowed(s) => s,
            TokStr::Shared(s) => s.as_ref(),
        }
    }
}

impl<'a> Borrow<str> for TokStr<'a> {
    #[inline]
    fn borrow(&self) -> &str {
        self.as_ref()
    }
}

impl<'a> Default for TokStr<'a> {
    #[inline]
    fn default() -> Self {
        TokStr::Borrowed("")
    }
}

impl<'a> hash::Hash for TokStr<'a> {
    #[inline]
    fn hash<H: hash::Hasher>(&self, state: &mut H) {
        self.as_ref().hash(state);
    }
}

impl<'a, T: AsRef<str>> PartialEq<T> for TokStr<'a> {
    #[inline]
    fn eq(&self, other: &T) -> bool {
        str::eq(self.as_ref(), other.as_ref())
    }
}

impl<'a, T: AsRef<str>> PartialOrd<T> for TokStr<'a> {
    #[inline]
    fn partial_cmp(&self, other: &T) -> Option<cmp::Ordering> {
        str::partial_cmp(self.as_ref(), other.as_ref())
    }
}

impl<'a> Eq for TokStr<'a> {}

impl<'a> Ord for TokStr<'a> {
    #[inline]
    fn cmp(&self, other: &Self) -> cmp::Ordering {
        str::cmp(self.as_ref(), other.as_ref())
    }
}

impl<'a> fmt::Display for TokStr<'a> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        str::fmt(self.as_ref(), f)
    }
}

impl<'a> fmt::Debug for TokStr<'a> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        str::fmt(self.as_ref(), f)
    }
}
