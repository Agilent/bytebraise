use regex::{Captures, Regex};
use std::borrow::Cow;
use std::collections::HashSet;

pub fn split_filter_empty<'a>(input: &'a str, separator: &'a str) -> impl Iterator<Item = &'a str> {
    input.split(separator).filter(|v| !v.is_empty())
}

/// Check whether every whitespace-separated word in `words` appears in `input`.
pub fn contains_words(input: &str, words: &str) -> bool {
    let available: HashSet<_> = input.split_whitespace().collect();
    words
        .split_whitespace()
        .all(|word| available.contains(word))
}

// https://stackoverflow.com/a/56923739
pub fn split_keep<'a>(r: &Regex, text: &'a str) -> Vec<&'a str> {
    let mut result = Vec::new();
    let mut last = 0;
    for matched in r.find_iter(text) {
        if last != matched.start() {
            result.push(&text[last..matched.start()]);
        }
        result.push(matched.as_str());
        last = matched.end();
    }
    if last < text.len() {
        result.push(&text[last..]);
    }
    result
}

// From https://docs.rs/regex/latest/regex/struct.Regex.html#method.replace_all
pub fn replace_all<E>(
    re: &Regex,
    haystack: &str,
    replacement: impl Fn(&Captures) -> Result<String, E>,
) -> Result<String, E> {
    let mut new = String::with_capacity(haystack.len());
    let mut last_match = 0;
    for caps in re.captures_iter(haystack) {
        let m = caps.get(0).unwrap();
        new.push_str(&haystack[last_match..m.start()]);
        new.push_str(&replacement(&caps)?);
        last_match = m.end();
    }
    new.push_str(&haystack[last_match..]);
    Ok(new)
}

pub trait ReplaceFallible {
    fn replace_fallible<'t, F, E>(&self, text: &'t str, rep: F) -> Result<Cow<'t, str>, E>
    where
        F: FnMut(&Captures) -> Result<String, E>;
}

impl ReplaceFallible for Regex {
    fn replace_fallible<'t, F, E>(&self, text: &'t str, mut rep: F) -> Result<Cow<'t, str>, E>
    where
        F: FnMut(&Captures) -> Result<String, E>,
    {
        let mut error = None;

        let ret = self.replace(text, |caps: &Captures| match rep(caps) {
            Err(e) => {
                error = Some(e);
                Cow::Borrowed("")
            }
            Ok(v) => Cow::Owned(v),
        });

        match error {
            Some(e) => Err(e),
            None => Ok(ret),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::split_keep;
    use regex::Regex;

    #[test]
    fn split_keep_preserves_zero_width_matches_at_utf8_boundaries() {
        let regex = Regex::new("").unwrap();
        assert_eq!(split_keep(&regex, "é猫"), ["", "é", "", "猫", ""]);
    }
}
