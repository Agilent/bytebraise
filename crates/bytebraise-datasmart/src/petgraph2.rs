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
#[cfg(feature = "python")]
use bytebraise_util::split::ReplaceFallible;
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
#[cfg(feature = "python")]
use std::{cell::Cell, rc::Rc};

#[cfg(test)]
#[path = "tests/expansion_cache.rs"]
mod cache_tests;

// TODO: check for latest version in upstream bitbake
static VAR_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{[a-zA-Z0-9\-_+./~]+?}").unwrap());

static PYTHON_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{@(?:\{.*?\}|.)+?\}").unwrap());

static WHITESPACE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s").unwrap());

#[derive(Debug, Default)]
pub struct DataSmart {
    #[cfg(feature = "python")]
    state: Rc<Store>,
    #[cfg(not(feature = "python"))]
    state: Store,
}

#[derive(Debug, Default)]
struct Store {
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
    #[cfg(feature = "python")]
    python: PythonState,
}

#[cfg(feature = "python")]
#[derive(Debug, Default)]
struct PythonState {
    read_depth: Cell<usize>,
    expansions: Cell<u64>,
    volatile_overrides: Cell<bool>,
    active: RefCell<Vec<PythonExpansion>>,
}

#[cfg(feature = "python")]
#[derive(Debug, Eq, PartialEq)]
enum PythonExpansion {
    Variable(String),
    Flag(String, String),
    Expression(String),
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

impl DataSmart {
    pub fn new() -> DataSmart {
        Self::default()
    }

    /// Copy the declarations into an independent datastore with empty caches.
    pub fn snapshot(&self) -> Self {
        let state = Store {
            ds: self.state.ds.clone(),
            vars: self.state.vars.clone(),
            key_order: self.state.key_order.clone(),
            varflags: self.state.varflags.clone(),
            override_registrations: self.state.override_registrations.clone(),
            ..Store::default()
        };
        Self {
            #[cfg(feature = "python")]
            state: Rc::new(state),
            #[cfg(not(feature = "python"))]
            state,
        }
    }

    fn state_mut(&mut self) -> &mut Store {
        #[cfg(feature = "python")]
        return Rc::get_mut(&mut self.state).expect("Python datastore view still active");

        #[cfg(not(feature = "python"))]
        &mut self.state
    }

    #[cfg(feature = "python")]
    pub(crate) fn python_read_handle(&self) -> Self {
        Self {
            state: Rc::clone(&self.state),
        }
    }

    #[cfg(feature = "python")]
    fn read_scope(&self) -> impl Drop + '_ {
        let python = &self.state.python;
        python.read_depth.set(python.read_depth.get() + 1);
        guard((), |_| {
            let depth = python.read_depth.get() - 1;
            python.read_depth.set(depth);
            if depth == 0 && python.volatile_overrides.replace(false) {
                self.state.active_overrides.borrow_mut().take();
            }
        })
    }

    fn register_overrides(&mut self, key: &str) {
        for (parent, selector) in override_parents(key) {
            let variants = self
                .state_mut()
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
        self.state_mut().override_registrations.remove(key);
        for (parent, selector) in override_parents(key) {
            if let Some(registrations) = self.state_mut().override_registrations.get_mut(parent)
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
        let state = self.state_mut();
        if state.expansion_cache.get_mut().invalidate(key) {
            *state.active_overrides.get_mut() = None;
        }
    }

    fn cached_read(
        &self,
        key: Dependency<'_>,
        cacheable: bool,
        read: impl FnOnce() -> DataSmartResult<Option<Value>>,
    ) -> DataSmartResult<Option<Value>> {
        let mut cache = self.state.expansion_cache.borrow_mut();
        cache.observe(key);
        if !cacheable || self.state.inside_compute_overrides.try_borrow().is_err() {
            drop(cache);
            return read();
        }

        let node = cache.node(key);
        if let Some(value) = cache.value(node) {
            return Ok(value.clone());
        }
        drop(cache);

        #[cfg(feature = "python")]
        let expansions = self.state.python.expansions.get();
        let value = self.observe_dependencies(node, read)?;
        #[cfg(feature = "python")]
        // A Python expression may depend on state outside the datastore.
        if self.state.python.expansions.get() != expansions
            || self.state.python.volatile_overrides.get()
        {
            return Ok(value);
        }

        self.state
            .expansion_cache
            .borrow_mut()
            .store(node, value.clone());
        Ok(value)
    }

    fn observe_dependencies<T>(
        &self,
        node: NodeIndex,
        evaluate: impl FnOnce() -> DataSmartResult<T>,
    ) -> DataSmartResult<T> {
        self.state.expansion_cache.borrow_mut().begin(node);
        let observation = guard(&self.state.expansion_cache, |cache| {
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
        let output = format!("{:?}", Dot::with_config(&self.state.ds, &[]));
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

        let value = self.expand_named(text, Some((var, None)))?;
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
                .expand_named(text, Some((var, None)))?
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
        let state = self.state_mut();

        // Lookup variable base (stem) and create if it doesn't exist
        let var_index = *state
            .vars
            .entry(base.to_string())
            .or_insert_with(|| state.ds.add_node(Variable::new(base)));

        let statements = &mut state.ds[var_index].statements;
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
        self.state_mut().key_order.insert(assignment_key);

        Ok(Some(var_index))
    }

    fn clear_runtime_overrides(&mut self, key: &str) -> DataSmartResult<()> {
        let Some(registrations) = self.state.override_registrations.get(key) else {
            return Ok(());
        };

        let variants = {
            #[cfg(feature = "python")]
            let _scope = self.read_scope();
            self.compute_overrides()?;
            let active = self.state.active_overrides.borrow();
            registrations
                .iter()
                .filter(|entry| {
                    active
                        .as_ref()
                        .is_some_and(|active| entry.is_active(active))
                })
                .map(|entry| entry.key.clone())
                .collect_vec()
        };

        for variant in variants {
            self.del_var(variant)?;
        }
        self.state_mut().override_registrations.remove(key);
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
        let state = self.state_mut();
        state.key_order.insert(var.to_owned());
        state
            .varflags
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

    /// Read a flag on the exact variable key, optionally expanding its text.
    ///
    /// Reading `_content` uses the variable's normal override selection instead.
    pub fn get_var_flag_value(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        if flag == "_content" {
            return self.get_var_value(var, false, expand, no_weak_default);
        }

        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        self.cached_read(
            Dependency::VarFlag(var, flag),
            expand && !no_weak_default,
            || {
                let Some(stored) = self
                    .state
                    .varflags
                    .get(var)
                    .and_then(|flags| flags.get(flag))
                else {
                    return Ok(None);
                };

                let weak_default = stored.weak_default.as_ref().filter(|_| !no_weak_default);
                let Some(value) = stored.value.as_ref().or(weak_default) else {
                    return Ok(None);
                };

                if expand && let Value::Text(text) = value {
                    return self
                        .expand_named(text, Some((var, Some(flag))))
                        .map(Value::Text)
                        .map(Some);
                }

                Ok(Some(value.clone()))
            },
        )
    }

    #[cfg(feature = "python")]
    pub(crate) fn get_var_flags(
        &self,
        var: &str,
        expand: Option<&HashSet<String>>,
        internal: bool,
    ) -> DataSmartResult<HashMap<String, Value>> {
        let _scope = self.read_scope();
        let mut result = HashMap::new();
        let expand_flag = |flag: &str| expand.is_some_and(|flags| flags.contains(flag));
        if let Some(flags) = self.state.varflags.get(var) {
            for flag in flags.keys() {
                if flag == "_content" || (!internal && flag.starts_with(['_', ':'])) {
                    continue;
                }
                if let Some(value) = self.get_var_flag_value(var, flag, expand_flag(flag), false)? {
                    result.insert(flag.clone(), value);
                }
            }
        }

        if internal
            && let Some(value) = self.get_var_value(var, true, expand_flag("_content"), true)?
        {
            result.insert("_content".to_owned(), value);
        }
        Ok(result)
    }

    /// Delete an explicitly set flag and its weak default, if any.
    pub fn del_var_flag(&mut self, var: &str, flag: &str) {
        let varflags = &mut self.state_mut().varflags;
        if let Some(flags) = varflags.get_mut(var)
            && flags.get(flag).is_some_and(|flag| flag.value.is_some())
        {
            flags.remove(flag);
            if flags.is_empty() {
                varflags.remove(var);
            }
            self.invalidate(Dependency::VarFlag(var, flag));
        }
    }

    fn remove_var_flags(&mut self, var: &str) {
        if let Some(flags) = self.state_mut().varflags.remove(var) {
            for flag in flags.keys() {
                self.invalidate(Dependency::VarFlag(var, flag));
            }
        }
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn expand<S: AsRef<str> + Debug>(&self, value: S) -> DataSmartResult<String> {
        self.expand_named(value.as_ref(), None)
    }

    pub(crate) fn expand_named(
        &self,
        value: &str,
        _name: Option<(&str, Option<&str>)>,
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

    #[cfg(feature = "python")]
    fn expand_python(
        &self,
        expression: &str,
        name: Option<(&str, Option<&str>)>,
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
                    var: name.map_or(expression, |(var, _)| var).to_owned(),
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

    /// Check whether the expanded variable contains every requested whitespace-separated word.
    pub fn contains_words(&self, var: &str, words: &str) -> DataSmartResult<bool> {
        let Some(value) = self.get_var(var, false, true, false)? else {
            return Ok(false);
        };

        let available: HashSet<_> = value.split_whitespace().collect();
        Ok(words
            .split_whitespace()
            .all(|word| available.contains(word)))
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn del_var<S: AsRef<str> + Debug>(&mut self, var: S) -> DataSmartResult<()> {
        let var = var.as_ref();
        self.state_mut().key_order.insert(var.to_owned());
        self.remove_var_flags(var);

        let parsed = parse_variable(var);

        // Deleting a literal key like "TEST:append" leaves deferred operations on TEST intact.
        if matches!(parsed.kind, OverrideOperation { .. }) {
            return Ok(());
        }

        self.invalidate(Dependency::Variable(var));
        self.unregister_overrides(var);

        let Some(var_index) = self.state.vars.get(&parsed.var_base).copied() else {
            return Ok(());
        };

        self.state_mut().ds[var_index]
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

        let registrations = self.state.override_registrations.get(old).cloned();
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
            self.state_mut()
                .override_registrations
                .insert(new.to_owned(), Vec::new());
            for entry in registrations {
                let destination = entry.key.replace(old, new);
                self.state_mut()
                    .override_registrations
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
        self.state_mut().key_order.insert(old.to_owned());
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

        let state = self.state_mut();
        let old_var_index = *state.vars.get(old_base)?;

        let old_statements = &mut state.ds[old_var_index].statements;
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

        let new_var_index = match state.vars.get(new_base) {
            Some(&idx) => idx,
            None => {
                let new_node = state.ds.add_node(Variable::new(new_base.clone()));
                state.vars.insert(new_base.clone(), new_node);
                new_node
            }
        };
        let destination = state.ds.node_weight_mut(new_var_index).unwrap();
        if moved_assignment && matches!(new_parsed.kind, Assignment) {
            destination.statements.retain(|stmt| {
                !matches!(stmt.lhs.kind, Assignment) || stmt.lhs.scope != new_parsed.scope
            });
        }
        destination.statements.extend(statements_to_move);

        if old_var_index != new_var_index && old_is_empty {
            state.vars.remove(old_base);
            state.ds.remove_node(old_var_index);
        }

        // A destination like TEST:append writes to TEST.
        let destination_key = new_parsed.assignment_key();
        if destination_key != new {
            self.invalidate(Dependency::Variable(&destination_key));
        }
        self.state_mut().key_order.insert(destination_key);

        Some(moved_assignment)
    }

    /// Replace references in stored values with the referenced variable's current unexpanded value.
    pub fn expand_varref<S: AsRef<str>>(&mut self, variable: S) -> DataSmartResult<()> {
        let variable = variable.as_ref();
        let reference = format!("${{{variable}}}");
        let value = self.get_var_value(variable, false, false, false)?;

        // Runtime writes preserve the positions of all keys present at entry.
        for index in 0..self.state.key_order.len() {
            let key = &self.state.key_order[index];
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
        for var in self.state.ds.node_weights() {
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
        let Ok(_computing) = self.state.inside_compute_overrides.try_borrow_mut() else {
            return Ok(());
        };
        if self.state.active_overrides.borrow().is_some() {
            return Ok(());
        }

        // The lookup that triggered this calculation can already be inside an expansion.
        let caller_references = self.state.expanding_vars.take();
        defer! {
            self.state.expanding_vars.replace(caller_references);
        }

        let override_node = self
            .state
            .expansion_cache
            .borrow_mut()
            .node(Dependency::ActiveOverrides);
        #[cfg(feature = "python")]
        let expansions = self.state.python.expansions.get();
        self.observe_dependencies(override_node, || {
            // A failed expansion must not leave a provisional override set cached.
            let pending = guard(&self.state.active_overrides, |active| {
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
                let mut active = self.state.active_overrides.borrow_mut();
                if active.as_ref() == Some(&next) {
                    break;
                }
                *active = Some(next);
            }
            ScopeGuard::into_inner(pending);
            Ok(())
        })?;
        #[cfg(feature = "python")]
        self.state
            .python
            .volatile_overrides
            .set(self.state.python.expansions.get() != expansions);
        Ok(())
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
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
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

        let variable = self
            .state
            .vars
            .get(&parsed.var_base)
            .map(|idx| &self.state.ds[*idx]);
        let registrations = self.state.override_registrations.get(var);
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
            self.state
                .expansion_cache
                .borrow_mut()
                .observe(Dependency::ActiveOverrides);
            self.compute_overrides()?;
        }
        let override_state = self.state.active_overrides.borrow();
        let empty_overrides = IndexSet::new();
        let override_state = override_state.as_ref().unwrap_or(&empty_overrides);

        let override_value = if let Some(registrations) = registrations.filter(|_| !parsing)
            && let Some(target) = select_override(registrations, override_state)
        {
            self.state
                .expansion_cache
                .borrow_mut()
                .observe(Dependency::Variable(target));
            // Resolve the selected key with its own overrides and weak default.
            self.resolve_var(target, false, false)?
                .map(|value| (target, value))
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

        let (mut value, mut pending_removals) = if let Some((target, selected)) = override_value {
            // Carry only expressions that removed a word from the selected variant.
            let expanded =
                self.expand_resolved(target, &selected.value, selected.pending_removals)?;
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
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        self.compute_overrides()?;

        let override_state = RefCell::borrow(&self.state.active_overrides);
        let mut keys: HashSet<_> = self
            .state
            .ds
            .node_weights()
            .flat_map(|variable| &variable.statements)
            .map(|stmt| stmt.lhs.assignment_key())
            .chain(self.state.varflags.keys().cloned())
            .collect();

        if let Some(active_overrides) = override_state.as_ref() {
            keys.extend(self.state.override_registrations.iter().filter_map(
                |(key, registrations)| {
                    registrations
                        .iter()
                        .any(|entry| entry.is_active(active_overrides))
                        .then(|| key.clone())
                },
            ));
        }

        Ok(keys.into_iter().sorted().collect_vec())
    }

    pub fn keys(&self) -> KeysIter {
        todo!();
    }
}
