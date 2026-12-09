/*!
Experimental implementation of BitBake data_smart with an ordered list of statements per variable.

Implemented:
    - setVar/getVar/delVar
    - expandKeys/expandVarref
    - overrides
    - operators
    - scalar variables and varflags
    - expansion caching

Major todos:
    - Non-string containers and native operations - this should print 3:
        python() {
            d.setVar("TEST2", 1)
            d.setVar("TEST2:append", 2)
            bb.fatal("TEST2 = " + str(d.getVar("TEST2")))
        }
    - Variable history
*/

use crate::Value;
use crate::errors::{DataSmartError, DataSmartResult};
use crate::expansion_cache::{Dependency, ExpansionCache};
use crate::keys_iter::KeysIter;
use crate::macros::get_var;
use crate::nodes::Variable;
use crate::variable_operation::{NormalOperator, Operator, OverrideOperator};
use crate::variable_parser::VariableExpressionKind::{Assignment, OverrideOperation};
use crate::variable_parser::{BITBAKE_OVERRIDE_REGEX, parse_statement, parse_variable};
use anyhow::{Context, bail};
use bytebraise_util::split::{replace_all, split_filter_empty, split_keep};
use fxhash::FxHashMap;
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;
use petgraph::dot::Dot;
use petgraph::graph::NodeIndex;
use petgraph::prelude::StableGraph;
use petgraph::stable_graph::DefaultIx;
use regex::{Captures, Regex};
use scopeguard::{ScopeGuard, defer, guard};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::fmt::Debug;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use std::sync::LazyLock;

#[cfg(test)]
#[path = "tests/expansion_cache.rs"]
mod cache_tests;

// TODO: check for latest version in upstream bitbake
static VAR_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{[a-zA-Z0-9\-_+./~]+?}").unwrap());

static PYTHON_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{@.+?}").unwrap());

static WHITESPACE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s").unwrap());

#[derive(Debug)]
pub struct DataSmart {
    ds: StableGraph<Variable, ()>,
    vars: FxHashMap<String, NodeIndex<DefaultIx>>,
    // expand_varref uses insertion order. Deleted keys keep their place.
    key_order: IndexSet<String>,
    // Ordinary flags use literal keys, including colons, and can exist without a variable value.
    varflags: FxHashMap<String, FxHashMap<String, VarFlag>>,
    override_registrations: FxHashMap<String, Vec<OverrideRegistration>>,
    expansion_cache: RefCell<ExpansionCache>,
    expanding_vars: RefCell<HashSet<String>>,
    active_overrides: RefCell<Option<IndexSet<String>>>,
    inside_compute_overrides: RefCell<()>,
}

#[derive(Clone, Debug, Default)]
struct VarFlag {
    value: Option<Value>,
    weak_default: Option<Value>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct OverrideRegistration {
    key: String,
    selector: Vec<String>,
}

impl OverrideRegistration {
    fn is_active(&self, active_overrides: &IndexSet<String>) -> bool {
        self.selector
            .iter()
            .all(|part| active_overrides.contains(part))
    }
}

struct ResolvedValue<'a> {
    value: Value,
    pending_removals: HashSet<&'a Value>,
}

struct ExpandedValue<'a> {
    value: Value,
    matched_removals: HashSet<&'a Value>,
}

fn override_parents(key: &str) -> impl Iterator<Item = (&str, &str)> {
    key.match_indices(':')
        .rev()
        .map(|(index, _)| (&key[..index], &key[index + 1..]))
        .take_while(|(parent, selector)| {
            !parent.is_empty() && BITBAKE_OVERRIDE_REGEX.is_match(selector)
        })
}

// BitBake reduces all active override variants together. Distinct selectors can collapse to the same
// key, so insertion order and replacement behavior are part of selection semantics.
fn select_override<'a>(
    registrations: &'a [OverrideRegistration],
    active_overrides: &IndexSet<String>,
) -> Option<&'a str> {
    let mut active: IndexMap<_, _> = registrations
        .iter()
        .filter(|entry| entry.is_active(active_overrides))
        .map(|entry| (entry.selector.clone(), entry.key.as_str()))
        .collect();

    let mut selected = None;
    let mut modified = true;
    while modified {
        modified = false;

        for active_override in active_overrides {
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

fn split_overrides<S: AsRef<str>>(input: S) -> Vec<String> {
    split_filter_empty(input.as_ref(), ":")
        .map(String::from)
        .collect()
}

impl Default for DataSmart {
    fn default() -> Self {
        Self::new()
    }
}

impl DataSmart {
    pub fn new() -> DataSmart {
        DataSmart {
            ds: StableGraph::new(),
            vars: FxHashMap::default(),
            key_order: IndexSet::new(),
            varflags: FxHashMap::default(),
            override_registrations: FxHashMap::default(),
            expansion_cache: RefCell::default(),
            expanding_vars: RefCell::default(),
            active_overrides: RefCell::new(None),
            inside_compute_overrides: RefCell::new(()),
        }
    }

    /// Copy the declarations into an independent datastore with empty caches.
    pub fn snapshot(&self) -> Self {
        Self {
            ds: self.ds.clone(),
            vars: self.vars.clone(),
            key_order: self.key_order.clone(),
            varflags: self.varflags.clone(),
            override_registrations: self.override_registrations.clone(),
            ..Self::new()
        }
    }

    fn register_overrides(&mut self, key: &str) {
        for (parent, selector) in override_parents(key) {
            let variants = self
                .override_registrations
                .entry(parent.to_owned())
                .or_default();
            let registration = OverrideRegistration {
                key: key.to_owned(),
                selector: split_overrides(selector),
            };
            if !variants.contains(&registration) {
                variants.push(registration);
                self.invalidate(Dependency::Variable(parent));
            }
        }
    }

    fn unregister_overrides(&mut self, key: &str) {
        self.override_registrations.remove(key);
        for (parent, selector) in override_parents(key) {
            if let Some(registrations) = self.override_registrations.get_mut(parent)
                && let Some(index) = registrations.iter().position(|entry| {
                    entry.key == key
                        && entry
                            .selector
                            .iter()
                            .map(String::as_str)
                            .eq(selector.split(':'))
                })
            {
                registrations.remove(index);
                self.invalidate(Dependency::Variable(parent));
            }
        }
    }

    fn invalidate(&mut self, key: Dependency<'_>) {
        if self.expansion_cache.get_mut().invalidate(key) {
            *self.active_overrides.get_mut() = None;
        }
    }

    fn cached_read(
        &self,
        key: Dependency<'_>,
        cacheable: bool,
        read: impl FnOnce() -> DataSmartResult<Option<Value>>,
    ) -> DataSmartResult<Option<Value>> {
        let mut cache = self.expansion_cache.borrow_mut();
        cache.observe(key);
        if !cacheable || self.inside_compute_overrides.try_borrow().is_err() {
            drop(cache);
            return read();
        }

        let node = cache.node(key);
        if let Some(value) = cache.value(node) {
            return Ok(value.clone());
        }
        drop(cache);

        let value = self.observe_dependencies(node, read)?;
        self.expansion_cache.borrow_mut().store(node, value.clone());
        Ok(value)
    }

    fn observe_dependencies<T>(
        &self,
        node: NodeIndex,
        evaluate: impl FnOnce() -> DataSmartResult<T>,
    ) -> DataSmartResult<T> {
        self.expansion_cache.borrow_mut().begin(node);
        let observation = guard(&self.expansion_cache, |cache| {
            cache.borrow_mut().finish(false);
        });
        let result = evaluate()?;
        ScopeGuard::into_inner(observation)
            .borrow_mut()
            .finish(true);
        Ok(result)
    }

    pub fn dump<P: AsRef<Path>>(&self, path: P) {
        let mut f = File::create(path).unwrap();
        let output = format!("{:?}", Dot::with_config(&self.ds, &[]));
        f.write_all(output.as_bytes()).unwrap();
    }

    fn expand_resolved<'a>(
        &self,
        var: &str,
        value: &Value,
        pending_removals: HashSet<&'a Value>,
    ) -> DataSmartResult<ExpandedValue<'a>> {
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

        let value = self.expand(text.as_str())?;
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
            for word in self.expand(text)?.split_whitespace() {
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

    pub(crate) fn set_var_ex<T: Into<String> + Debug, S: Into<String> + Debug>(
        &mut self,
        var: T,
        value: S,
        parsing: bool,
        normal_operator: NormalOperator,
    ) -> DataSmartResult<Option<NodeIndex<DefaultIx>>> {
        self.set_var_value_ex(var, Value::Text(value.into()), parsing, normal_operator)
    }

    #[tracing::instrument(skip(self), ret)]
    fn set_var_value_ex<T: Into<String> + Debug>(
        &mut self,
        var: T,
        value: Value,
        parsing: bool,
        normal_operator: NormalOperator,
    ) -> DataSmartResult<Option<NodeIndex<DefaultIx>>> {
        let var = var.into();

        let Some(stmt_node) = parse_statement(&var, normal_operator, value) else {
            return Ok(None);
        };
        let runtime_assignment =
            !parsing && stmt_node.resolved_operator() == Operator::Normal(NormalOperator::Assign);
        if runtime_assignment {
            self.clear_runtime_overrides(&var)?;
        }

        let assignment_key = stmt_node.lhs.assignment_key();
        self.register_overrides(&assignment_key);
        let base = stmt_node.lhs.var_base.clone();

        // Lookup variable base (stem) and create if it doesn't exist
        let var_index = *self
            .vars
            .entry(base.to_string())
            .or_insert_with(|| self.ds.add_node(Variable::new(base)));

        let statements = &mut self.ds[var_index].statements;
        if runtime_assignment {
            statements.retain(|stmt| {
                stmt.lhs.scope != stmt_node.lhs.scope
                    || stmt.resolved_operator() == Operator::Normal(NormalOperator::WeakDefault)
            });
        } else if normal_operator == NormalOperator::Assign {
            statements.retain(|stmt| {
                stmt.resolved_operator() != Operator::Normal(NormalOperator::Assign)
                    || stmt_node.lhs != stmt.lhs
            });
        }

        statements.push(stmt_node);
        self.invalidate(Dependency::Variable(&assignment_key));
        self.key_order.insert(assignment_key);

        Ok(Some(var_index))
    }

    fn clear_runtime_overrides(&mut self, key: &str) -> DataSmartResult<()> {
        let Some(registrations) = self.override_registrations.get(key) else {
            return Ok(());
        };

        self.compute_overrides()?;
        let active = self.active_overrides.get_mut().as_ref();
        let variants = registrations
            .iter()
            .filter(|entry| active.is_some_and(|active| entry.is_active(active)))
            .map(|entry| entry.key.clone())
            .collect_vec();

        for variant in variants {
            self.del_var(variant)?;
        }
        self.override_registrations.remove(key);
        Ok(())
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn set_var<T: Into<String> + Debug, S: Into<String> + Debug>(
        &mut self,
        var: T,
        value: S,
        parsing: bool,
    ) -> DataSmartResult<Option<NodeIndex<DefaultIx>>> {
        self.set_var_value(var, Value::Text(value.into()), parsing)
    }

    /// Set a value using the same assignment and override rules as `set_var`.
    pub fn set_var_value<T: Into<String> + Debug>(
        &mut self,
        var: T,
        value: Value,
        parsing: bool,
    ) -> DataSmartResult<Option<NodeIndex<DefaultIx>>> {
        self.set_var_value_ex(var, value, parsing, NormalOperator::Assign)
    }

    /// Set an ordinary string flag on the exact variable key.
    pub fn set_var_flag(&mut self, var: &str, flag: &str, value: impl Into<String>) {
        self.set_var_flag_value(var, flag, Value::Text(value.into()));
    }

    /// Set an ordinary flag on the exact variable key.
    pub fn set_var_flag_value(&mut self, var: &str, flag: &str, value: Value) {
        self.var_flag_mut(var, flag).value = Some(value);
        self.invalidate(Dependency::VarFlag(var, flag));
    }

    pub(crate) fn set_var_flag_weak_default(&mut self, var: &str, flag: &str, value: String) {
        self.var_flag_mut(var, flag).weak_default = Some(Value::Text(value));
        self.invalidate(Dependency::VarFlag(var, flag));
    }

    fn var_flag_mut(&mut self, var: &str, flag: &str) -> &mut VarFlag {
        self.key_order.insert(var.to_owned());
        self.varflags
            .entry(var.to_owned())
            .or_default()
            .entry(flag.to_owned())
            .or_default()
    }

    /// Read an ordinary flag as text, optionally expanding it.
    pub fn get_var_flag(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<String>> {
        let value = self.get_var_flag_value(var, flag, expand, no_weak_default)?;
        Ok(value
            .map(|value| value.into_text(|| format!("{var}[{flag}]")))
            .transpose()?)
    }

    /// Read an ordinary flag on the exact variable key, optionally expanding its text.
    pub fn get_var_flag_value(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        // TODO: For BitBake API compatibility, delegate `_content` reads to `get_var`.
        self.cached_read(
            Dependency::VarFlag(var, flag),
            expand && !no_weak_default,
            || {
                let Some(flag) = self.varflags.get(var).and_then(|flags| flags.get(flag)) else {
                    return Ok(None);
                };

                let weak_default = flag.weak_default.as_ref().filter(|_| !no_weak_default);
                let Some(value) = flag.value.as_ref().or(weak_default) else {
                    return Ok(None);
                };

                if expand && let Value::Text(text) = value {
                    return self.expand(text.as_str()).map(Value::Text).map(Some);
                }

                Ok(Some(value.clone()))
            },
        )
    }

    /// Delete an explicitly set flag and its weak default, if any.
    pub fn del_var_flag(&mut self, var: &str, flag: &str) {
        if let Some(flags) = self.varflags.get_mut(var)
            && flags.get(flag).is_some_and(|flag| flag.value.is_some())
        {
            flags.remove(flag);
            if flags.is_empty() {
                self.varflags.remove(var);
            }
            self.invalidate(Dependency::VarFlag(var, flag));
        }
    }

    fn remove_var_flags(&mut self, var: &str) {
        if let Some(flags) = self.varflags.remove(var) {
            for flag in flags.keys() {
                self.invalidate(Dependency::VarFlag(var, flag));
            }
        }
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn expand<S: AsRef<str> + Debug>(&self, value: S) -> DataSmartResult<String> {
        let mut value = value.as_ref().to_owned();

        while value.contains("${") {
            let new_value = replace_all(
                &VAR_EXPANSION_REGEX,
                value.as_str(),
                |caps: &Captures| -> DataSmartResult<String> {
                    let match_str = caps.get(0).unwrap().as_str();
                    let referenced_var = &match_str[2..match_str.len() - 1];

                    if !self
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
                        self.expanding_vars.borrow_mut().remove(referenced_var);
                    }

                    Ok(get_var!(self, referenced_var)?.unwrap_or_else(|| match_str.to_owned()))
                },
            )?;

            if value == new_value {
                break;
            }
            value = new_value;
        }

        Ok(value)
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn del_var<S: AsRef<str> + Debug>(&mut self, var: S) -> DataSmartResult<()> {
        let var = var.as_ref();
        self.key_order.insert(var.to_owned());
        self.remove_var_flags(var);

        let parsed = parse_variable(var);

        // Deleting a literal key like "TEST:append" leaves deferred operations on TEST intact.
        if matches!(parsed.kind, OverrideOperation { .. }) {
            return Ok(());
        }

        self.invalidate(Dependency::Variable(var));
        self.unregister_overrides(var);

        let Some(var_index) = self.vars.get(&parsed.var_base).copied() else {
            return Ok(());
        };

        self.ds[var_index]
            .statements
            .retain(|stmt| stmt.lhs.scope != parsed.scope);

        Ok(())
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn rename_var<A: AsRef<str> + Debug, B: AsRef<str> + Debug>(
        &mut self,
        old: A,
        new: B,
    ) -> DataSmartResult<()> {
        let old = old.as_ref();
        let new = new.as_ref();

        if old == new {
            bail!("Calling renameVar with equivalent keys {old} is invalid");
        }

        self.rename_key(old, new, true);
        Ok(())
    }

    fn rename_key(&mut self, old: &str, new: &str, recurse: bool) {
        if old == new {
            return;
        }

        let registrations = self.override_registrations.get(old).cloned();
        let moved_assignment = self.move_statements(old, new);
        if moved_assignment.is_none() && registrations.is_none() {
            return;
        }

        self.invalidate(Dependency::Variable(old));
        self.invalidate(Dependency::Variable(new));
        if moved_assignment == Some(true) {
            self.register_overrides(&parse_variable(new).assignment_key());
        }

        if let Some(registrations) = registrations {
            self.override_registrations
                .insert(new.to_owned(), Vec::new());
            for entry in registrations {
                let destination = entry.key.replace(old, new);
                self.override_registrations
                    .entry(new.to_owned())
                    .or_default()
                    .push(OverrideRegistration {
                        key: destination.clone(),
                        selector: entry.selector,
                    });

                if recurse {
                    self.rename_key(&entry.key, &destination, true);
                }
            }
        }

        if moved_assignment != Some(true) {
            self.register_overrides(new);
        }
        self.unregister_overrides(old);
        self.remove_var_flags(old);
        self.key_order.insert(old.to_owned());
    }

    // Return whether the moved statements included an assignment to the exact source key.
    fn move_statements(&mut self, old: &str, new: &str) -> Option<bool> {
        let old_parsed = parse_variable(old);
        let new_parsed = parse_variable(new);

        // Override operations belong to their base variable; they are not standalone keys.
        if matches!(old_parsed.kind, OverrideOperation { .. }) {
            return None;
        }

        let old_base = &old_parsed.var_base;
        let new_base = &new_parsed.var_base;

        let old_var_index = *self.vars.get(old_base)?;

        let old_statements = &mut self.ds[old_var_index].statements;
        let mut moved_assignment = false;
        let statements_to_move: Vec<_> = old_statements
            .extract_if(.., |stmt| stmt.lhs.scope == old_parsed.scope)
            .map(|mut stmt| {
                match stmt.lhs.kind {
                    Assignment => {
                        stmt.lhs = new_parsed.clone();
                        moved_assignment = true;
                    }
                    OverrideOperation { .. } => {
                        stmt.lhs.var_base.clone_from(new_base);
                        stmt.lhs.scope.clone_from(&new_parsed.scope);
                    }
                }
                stmt
            })
            .collect();

        if statements_to_move.is_empty() {
            return None;
        }

        let old_is_empty = old_statements.is_empty();

        let new_var_index = match self.vars.get(new_base) {
            Some(&idx) => idx,
            None => {
                let new_node = self.ds.add_node(Variable::new(new_base.clone()));
                self.vars.insert(new_base.clone(), new_node);
                new_node
            }
        };
        let destination = self.ds.node_weight_mut(new_var_index).unwrap();
        if moved_assignment && matches!(new_parsed.kind, Assignment) {
            destination.statements.retain(|stmt| {
                !matches!(stmt.lhs.kind, Assignment) || stmt.lhs.scope != new_parsed.scope
            });
        }
        destination.statements.extend(statements_to_move);

        if old_var_index != new_var_index && old_is_empty {
            self.vars.remove(old_base);
            self.ds.remove_node(old_var_index);
        }

        // A destination like TEST:append writes to TEST.
        let destination_key = new_parsed.assignment_key();
        if destination_key != new {
            self.invalidate(Dependency::Variable(&destination_key));
        }
        self.key_order.insert(destination_key);

        Some(moved_assignment)
    }

    /// Replace references in stored values with the referenced variable's current unexpanded value.
    pub fn expand_varref<S: AsRef<str>>(&mut self, variable: S) -> DataSmartResult<()> {
        let variable = variable.as_ref();
        let reference = format!("${{{variable}}}");
        let value = self.get_var_value(variable, false, false, false)?;

        // Runtime writes preserve the positions of all keys present at entry.
        for index in 0..self.key_order.len() {
            let key = &self.key_order[index];
            let Some(Value::Text(referrer)) = self.get_var_value(key, false, false, false)? else {
                continue;
            };
            if referrer.contains(&reference) {
                let value = value
                    .as_ref()
                    .with_context(|| {
                        format!("cannot expand reference to unset variable {variable}")
                    })?
                    .require_text(variable)?;
                self.set_var(key.clone(), referrer.replace(&reference, value), false)?;
            }
        }

        Ok(())
    }

    #[tracing::instrument(skip_all)]
    pub fn expand_keys(&mut self) -> DataSmartResult<Vec<String>> {
        let mut renames = Vec::new();
        for key in self.get_all_keys()? {
            if !key.contains("${") {
                continue;
            }

            let expanded = self.expand(&key)?;
            if key == expanded {
                continue;
            }

            renames.push((key, expanded));
        }

        let mut old_keys = Vec::with_capacity(renames.len());
        for (old, new) in renames {
            tracing::trace!(%old, %new, "Rename expanded key");
            self.rename_key(&old, &new, false);
            old_keys.push(old);
        }

        // Sanity check: did we actually expand everything?
        for var in self.ds.node_weights() {
            for stmt in &var.statements {
                let o = stmt.lhs.override_string();
                if !o.is_empty() {
                    assert!(!o.contains("${"));
                }
            }
        }

        Ok(old_keys)
    }

    fn compute_overrides(&self) -> DataSmartResult<()> {
        let Ok(_computing) = self.inside_compute_overrides.try_borrow_mut() else {
            return Ok(());
        };
        if self.active_overrides.borrow().is_some() {
            return Ok(());
        }

        // The lookup that triggered this calculation can already be inside an expansion.
        let caller_references = self.expanding_vars.take();
        defer! {
            self.expanding_vars.replace(caller_references);
        }

        let override_node = self
            .expansion_cache
            .borrow_mut()
            .node(Dependency::ActiveOverrides);
        self.observe_dependencies(override_node, || {
            // A failed expansion must not leave a provisional override set cached.
            let pending = guard(&self.active_overrides, |active| {
                active.borrow_mut().take();
            });

            // Keep dependencies from every pass, including the inputs to the initial selection.
            for _ in 0..10 {
                let value = self.get_var_value("OVERRIDES", false, true, false)?;
                let overrides = match value.as_ref() {
                    None | Some(Value::Bool(false) | Value::Integer(0)) => "",
                    Some(value) => value.require_text("OVERRIDES")?,
                };
                let next = split_filter_empty(overrides, ":")
                    .map(String::from)
                    .collect();
                let mut active = self.active_overrides.borrow_mut();
                if active.as_ref() == Some(&next) {
                    break;
                }
                *active = Some(next);
            }
            ScopeGuard::into_inner(pending);
            Ok(())
        })
    }

    /// Read a variable as text, optionally expanding it.
    pub fn get_var<S: AsRef<str> + Debug>(
        &self,
        var: S,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<String>> {
        let var = var.as_ref();
        let value = self.get_var_value(var, parsing, expand, no_weak_default)?;
        Ok(value
            .map(|value| value.into_text(|| var.to_owned()))
            .transpose()?)
    }

    /// Read a variable, optionally expanding its text.
    #[tracing::instrument(skip(self), ret)]
    pub fn get_var_value<S: AsRef<str> + Debug>(
        &self,
        var: S,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        let var = var.as_ref();
        self.cached_read(
            Dependency::Variable(var),
            expand && !parsing && !no_weak_default,
            || {
                let Some(resolved) = self.resolve_var(var, parsing, no_weak_default)? else {
                    return Ok(None);
                };

                if expand {
                    self.expand_resolved(var, &resolved.value, resolved.pending_removals)
                        .map(|expanded| Some(expanded.value))
                } else {
                    Ok(Some(resolved.value))
                }
            },
        )
    }

    fn resolve_var(
        &self,
        var: &str,
        parsing: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<ResolvedValue<'_>>> {
        let parsed = parse_variable(var);

        // If an override-style operator is present, then it will never match so return None
        // TODO: what if someone adds one to OVERRIDES?
        if matches!(parsed.kind, OverrideOperation { .. }) {
            return Ok(None);
        }

        let variable = self.vars.get(&parsed.var_base).map(|idx| &self.ds[*idx]);
        let registrations = self.override_registrations.get(var);
        if variable.is_none() && registrations.is_none() {
            return Ok(None);
        }

        let statements = variable.map_or(&[][..], |variable| variable.statements.as_slice());
        let scoped_statements = statements
            .iter()
            .filter(|statement| statement.lhs.scope == parsed.scope);
        let uses_overrides = !parsing
            && (registrations.is_some_and(|entries| !entries.is_empty())
                || scoped_statements.clone().any(|statement| {
                    matches!(&statement.lhs.kind, OverrideOperation { filter, .. } if !filter.is_empty())
                }));

        if uses_overrides {
            self.expansion_cache
                .borrow_mut()
                .observe(Dependency::ActiveOverrides);
            self.compute_overrides()?;
        }
        let override_state = self.active_overrides.borrow();
        let empty_overrides = IndexSet::new();
        let override_state = override_state.as_ref().unwrap_or(&empty_overrides);

        let override_value = if let Some(registrations) = registrations.filter(|_| !parsing)
            && let Some(target) = select_override(registrations, override_state)
        {
            self.expansion_cache
                .borrow_mut()
                .observe(Dependency::Variable(target));
            // Resolve the selected key with its own overrides and weak default.
            self.resolve_var(target, false, false)?
        } else {
            None
        };

        let mut operations: Vec<_> = scoped_statements
            .filter(|statement| match &statement.lhs.kind {
                Assignment => override_value.is_none(),
                OverrideOperation { filter, .. } => !parsing && filter.is_subset(override_state),
            })
            .collect();

        // Stable sorting preserves declaration order within each evaluation phase.
        operations.sort_by_key(|statement| match statement.resolved_operator() {
            Operator::Normal(_) => 0,
            Operator::Override(OverrideOperator::Append) => 1,
            Operator::Override(OverrideOperator::Prepend) => 2,
            Operator::Override(OverrideOperator::Remove) => 3,
        });

        tracing::trace!(var, ?operations, "Selected variable operations");

        let (mut value, mut pending_removals) = if let Some(selected) = override_value {
            // Carry only expressions that removed a word from the selected variant.
            let expanded = self.expand_resolved(var, &selected.value, selected.pending_removals)?;
            (Some(selected.value), expanded.matched_removals)
        } else {
            (None, HashSet::new())
        };
        let mut weak_default = None;

        for statement in operations {
            let rhs = &statement.rhs;
            match statement.resolved_operator() {
                Operator::Normal(normal_operator) => match normal_operator {
                    NormalOperator::Assign => value = Some(rhs.clone()),
                    NormalOperator::Default => {
                        value.get_or_insert_with(|| rhs.clone());
                    }
                    NormalOperator::WeakDefault => {
                        if !no_weak_default {
                            weak_default = Some(rhs);
                        }
                    }
                    NormalOperator::DotEqual | NormalOperator::PlusEqual => {
                        let mut text = value
                            .take()
                            .map(Value::into_metadata_text)
                            .unwrap_or_default();
                        if normal_operator == NormalOperator::PlusEqual {
                            text.push(' ');
                        }
                        text.push_str(rhs.require_text(var)?);
                        value = Some(Value::Text(text));
                    }
                    NormalOperator::EqualDot | NormalOperator::EqualPlus => {
                        let rhs = rhs.require_text(var)?;
                        let separator = if normal_operator == NormalOperator::EqualPlus {
                            " "
                        } else {
                            ""
                        };
                        let text = value
                            .take()
                            .map(Value::into_metadata_text)
                            .unwrap_or_default();
                        value = Some(Value::Text(format!("{rhs}{separator}{text}")));
                    }
                },
                Operator::Override(override_operator) => {
                    // Deferred operations use the weak default if no immediate write set a value.
                    if value.is_none() {
                        value = weak_default.take().cloned();
                    }

                    match override_operator {
                        OverrideOperator::Remove => {
                            pending_removals.insert(rhs);
                        }
                        OverrideOperator::Append | OverrideOperator::Prepend => {
                            let rhs = rhs.require_text(var)?;
                            let mut text = value
                                .take()
                                .map(|value| value.into_text(|| var.to_owned()))
                                .transpose()?
                                .unwrap_or_default();
                            if override_operator == OverrideOperator::Append {
                                text.push_str(rhs);
                            } else {
                                text.insert_str(0, rhs);
                            }
                            value = Some(Value::Text(text));
                        }
                    }
                }
            }
        }

        Ok(value
            .or_else(|| weak_default.cloned())
            .map(|value| ResolvedValue {
                value,
                pending_removals,
            }))
    }

    pub fn get_all_keys(&self) -> DataSmartResult<Vec<String>> {
        self.compute_overrides()?;

        let override_state = RefCell::borrow(&self.active_overrides);
        let mut keys: HashSet<_> = self
            .ds
            .node_weights()
            .flat_map(|variable| &variable.statements)
            .map(|stmt| stmt.lhs.assignment_key())
            .chain(self.varflags.keys().cloned())
            .collect();

        if let Some(active_overrides) = override_state.as_ref() {
            keys.extend(
                self.override_registrations
                    .iter()
                    .filter_map(|(key, registrations)| {
                        registrations
                            .iter()
                            .any(|entry| entry.is_active(active_overrides))
                            .then(|| key.clone())
                    }),
            );
        }

        Ok(keys.into_iter().sorted().collect_vec())
    }

    pub fn keys(&self) -> KeysIter {
        todo!();
    }
}
