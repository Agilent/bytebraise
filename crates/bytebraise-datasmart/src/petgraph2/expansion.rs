use super::DataSmart;
#[cfg(feature = "python")]
use super::PythonExpansion;
use crate::Value;
use crate::errors::{DataSmartError, DataSmartResult};
use crate::macros::get_var;
use crate::variable_parser::ExactKey;
#[cfg(not(feature = "python"))]
use anyhow::bail;
#[cfg(feature = "python")]
use bytebraise_util::split::ReplaceFallible;
use bytebraise_util::split::{replace_all, split_keep};
use regex::{Captures, Regex};
use scopeguard::defer;
use std::collections::{HashMap, HashSet};
use std::sync::LazyLock;

impl DataSmart {
    pub(crate) fn expand_named(
        &self,
        value: &str,
        _name: Option<(ExactKey<&str>, Option<&str>)>,
    ) -> DataSmartResult<String> {
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        let mut value = value.to_owned();

        while value.contains("${") {
            let new_value = replace_all(
                &VAR_EXPANSION_REGEX,
                value.as_str(),
                |caps: &Captures| -> DataSmartResult<String> {
                    let match_str = caps.get(0).unwrap().as_str();
                    let referenced_var = &match_str[2..match_str.len() - 1];

                    if !self
                        .state
                        .expanding_vars
                        .borrow_mut()
                        .insert(referenced_var.to_owned())
                    {
                        return Err(DataSmartError::RecursiveReferenceError {
                            var: referenced_var.to_owned(),
                        }
                        .into());
                    }

                    defer! {
                        self.state.expanding_vars.borrow_mut().remove(referenced_var);
                    }

                    Ok(get_var!(self, referenced_var)?.unwrap_or_else(|| match_str.to_owned()))
                },
            )?;

            let new_value = if new_value.contains("${@") {
                #[cfg(feature = "python")]
                {
                    PYTHON_EXPANSION_REGEX
                        .replace_fallible(&new_value, |caps: &Captures| {
                            self.expand_python(caps.get(0).unwrap().as_str(), _name)
                        })?
                        .into_owned()
                }
                #[cfg(not(feature = "python"))]
                {
                    if let Some(expression) = PYTHON_EXPANSION_REGEX.find(&new_value) {
                        bail!(
                            "built without Python support, but attempted to expand {}",
                            expression.as_str()
                        );
                    }
                    new_value
                }
            } else {
                new_value
            };

            if value == new_value {
                break;
            }
            value = new_value;
        }

        Ok(value)
    }

    pub(super) fn expand_resolved<'a>(
        &self,
        key: ExactKey<&str>,
        value: &Value,
        pending_removals: HashSet<&'a Value>,
    ) -> DataSmartResult<ExpandedValue<'a>> {
        let var = key.as_str();
        let Value::Text(text) = value else {
            if !pending_removals.is_empty()
                && !matches!(value, Value::Bool(false) | Value::Integer(0))
            {
                return Err(value.expected_text(format!("{var}:remove")).into());
            }

            return Ok(ExpandedValue {
                value: value.clone(),
                matched_removals: HashSet::new(),
            });
        };

        let value = self.expand_named(text, Some((key, None)))?;
        if value.is_empty() || pending_removals.is_empty() {
            return Ok(ExpandedValue {
                value: Value::Text(value),
                matched_removals: HashSet::new(),
            });
        }

        let mut removals_by_word = HashMap::new();
        for expression in pending_removals {
            let text = expression
                .as_str()
                .ok_or_else(|| expression.expected_text(format!("{var}:remove")))?;
            for word in self
                .expand_named(text, Some((key, None)))?
                .split_whitespace()
            {
                removals_by_word
                    .entry(word.to_owned())
                    .or_insert_with(Vec::new)
                    .push(expression);
            }
        }

        let mut matched_removals = HashSet::new();
        let value = split_keep(&WHITESPACE_REGEX, &value)
            .into_iter()
            .filter(|word| {
                if let Some(expressions) = removals_by_word.get(*word) {
                    matched_removals.extend(expressions.iter().copied());
                    false
                } else {
                    true
                }
            })
            .collect();
        Ok(ExpandedValue {
            value: Value::Text(value),
            matched_removals,
        })
    }

    #[cfg(feature = "python")]
    fn expand_python(
        &self,
        expression: &str,
        name: Option<(ExactKey<&str>, Option<&str>)>,
    ) -> DataSmartResult<String> {
        if VAR_EXPANSION_REGEX.is_match(expression) {
            return Ok(expression.to_owned());
        }

        let target = match name {
            Some((var, Some(flag))) => PythonExpansion::Flag(var.to_owned(), flag.to_owned()),
            Some((var, None)) => PythonExpansion::Variable(var.to_owned()),
            None => PythonExpansion::Expression(expression.to_owned()),
        };
        let python = &self.state.python;
        {
            let mut active = python.active.borrow_mut();
            if active.contains(&target) {
                return Err(DataSmartError::RecursiveReferenceError {
                    var: name
                        .map_or(expression, |(var, _)| var.into_inner())
                        .to_owned(),
                }
                .into());
            }
            active.push(target);
        }
        defer! {
            python.active.borrow_mut().pop();
        }
        python
            .expansions
            .set(python.expansions.get().wrapping_add(1));
        crate::python::eval_inline(self, expression)
    }
}

/// Result of reference expansion and word removal.
pub(super) struct ExpandedValue<'a> {
    /// Expanded value after removing matching words.
    pub(super) value: Value,
    /// Borrowed `:remove` expressions that removed a word and can carry over to a parent lookup.
    pub(super) matched_removals: HashSet<&'a Value>,
}

// TODO: check for latest version in upstream bitbake
static VAR_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{[a-zA-Z0-9\-_+./~]+?}").unwrap());

static PYTHON_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{@(?:\{.*?\}|.)+?\}").unwrap());

static WHITESPACE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s").unwrap());
