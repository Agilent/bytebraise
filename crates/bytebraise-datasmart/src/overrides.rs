use crate::variable_parser::{BITBAKE_OVERRIDE_REGEX, ExactKey};
use bytebraise_util::split::split_filter_empty;
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;

/// Active overrides with order-sensitive equality for precedence and convergence.
#[derive(Debug, Default)]
pub(super) struct ActiveOverrides(
    /// Unique names in the order they appear in `OVERRIDES`.
    IndexSet<String>,
);

impl ActiveOverrides {
    pub(super) fn parse(value: &str) -> Self {
        Self(split_filter_empty(value, ":").map(String::from).collect())
    }

    pub(super) fn contains_all<'a>(&self, required: impl IntoIterator<Item = &'a String>) -> bool {
        required.into_iter().all(|name| self.0.contains(name))
    }

    fn iter(&self) -> impl Iterator<Item = &String> {
        self.0.iter()
    }
}

impl PartialEq for ActiveOverrides {
    fn eq(&self, other: &Self) -> bool {
        self.0.as_slice() == other.0.as_slice()
    }
}

impl Eq for ActiveOverrides {}

/// Links a variant key to a parent key in the datastore's override registrations.
/// For `ITEM:a:b`, the selector is `[a, b]` under `ITEM` and `[b]` under `ITEM:a`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) struct OverrideRegistration {
    /// Full key of the variant to resolve when selected.
    pub(super) key: ExactKey,
    /// Overrides that must all be active for this variant to apply to the parent.
    pub(super) selector: Vec<String>,
}

impl OverrideRegistration {
    pub(super) fn is_active(&self, active_overrides: &ActiveOverrides) -> bool {
        active_overrides.contains_all(&self.selector)
    }
}

// BitBake reduces all active override variants together. Distinct selectors can collapse to the same
// key, so insertion order and replacement behavior are part of selection semantics.
pub(super) fn select_override<'a>(
    registrations: &'a [OverrideRegistration],
    active_overrides: &ActiveOverrides,
) -> Option<ExactKey<&'a str>> {
    let mut active: IndexMap<_, _> = registrations
        .iter()
        .filter(|entry| entry.is_active(active_overrides))
        .map(|entry| (entry.selector.clone(), entry.key.as_borrowed()))
        .collect();

    let mut selected = None;
    let mut modified = true;
    while modified {
        modified = false;

        for active_override in active_overrides.iter() {
            let selectors = active.keys().cloned().collect_vec();
            for selector in selectors {
                if selector.last() != Some(active_override) {
                    continue;
                }
                let Some(target_key) = active.shift_remove(&selector) else {
                    continue;
                };

                if selector.len() == 1 {
                    selected = Some(target_key);
                    continue;
                }

                let reduced_selector = selector
                    .into_iter()
                    .enumerate()
                    .filter_map(|(index, part)| {
                        (index == 0 || &part != active_override).then_some(part)
                    })
                    .collect();
                // Replacing a selector keeps its position. A new selector is appended.
                active.insert(reduced_selector, target_key);
                modified = true;
            }
        }
    }

    selected
}

/// Splits a key at each colon from right to left, yielding the parent key and its override selector.
/// Stops if the parent is empty or the selector does not start with a lowercase ASCII letter or digit.
///
/// Each selector identifies the overrides that must be active for the variant to apply to that parent.
///
/// ```text
/// override_parents("ITEM:a:b") -> [("ITEM:a", "b"), ("ITEM", "a:b")]
/// ```
pub(super) fn override_parents(
    key: ExactKey<&str>,
) -> impl Iterator<Item = (ExactKey<&str>, &str)> {
    let key = key.into_inner();
    key.match_indices(':')
        .rev()
        .map(|(index, _)| (&key[..index], &key[index + 1..]))
        .take_while(|(parent, selector)| {
            !parent.is_empty() && BITBAKE_OVERRIDE_REGEX.is_match(selector)
        })
        .map(|(parent, selector)| (ExactKey::new(parent), selector))
}

pub(super) fn split_overrides<S: AsRef<str>>(input: S) -> Vec<String> {
    split_filter_empty(input.as_ref(), ":")
        .map(String::from)
        .collect()
}
