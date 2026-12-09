/*!
Experimental algorithmic implementation of BitBake data_smart using a priority heap to encode
operations.

Implemented:
    - setVar/getVar/delVar
    - expandKeys
    - overrides
    - operators

Major todos:
    - Caching
    - Non-string data - this should print 3:
        python() {
            d.setVar("TEST2", 1)
            d.setVar("TEST2:append", 2)
            bb.fatal("TEST2 = " + str(d.getVar("TEST2")))
        }
    - Varflags
    - Variable history
*/

use crate::errors::{DataSmartError, DataSmartResult};
use crate::keys_iter::KeysIter;
use crate::macros::get_var;
use crate::nodes::{ResolvedOperation, Variable};
use crate::variable_operation::{NormalOperator, Operator, OverrideOperator};
use crate::variable_parser::VariableExpressionKind::{Assignment, OverrideOperation};
use crate::variable_parser::{BITBAKE_OVERRIDE_REGEX, parse_statement, parse_variable};
use anyhow::bail;
use bytebraise_util::fifo_heap::FifoHeap;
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
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt::Debug;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use std::sync::LazyLock;

// TODO: check for latest version in upstream bitbake
static VAR_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{[a-zA-Z0-9\-_+./~]+?}").unwrap());

static PYTHON_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{@.+?}").unwrap());

static WHITESPACE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s").unwrap());

#[derive(Debug)]
struct ExpansionState {
    visited: HashSet<String>,
}

impl ExpansionState {
    pub fn new() -> Self {
        ExpansionState {
            visited: HashSet::new(),
        }
    }
}

#[derive(Debug)]
pub struct DataSmart {
    ds: StableGraph<Variable, ()>,
    vars: FxHashMap<String, NodeIndex<DefaultIx>>,
    override_registrations: FxHashMap<String, Vec<OverrideRegistration>>,
    expand_state: RefCell<Option<ExpansionState>>,
    active_overrides: RefCell<Option<IndexSet<String>>>,
    inside_compute_overrides: RefCell<()>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct OverrideRegistration {
    key: String,
    selector: Vec<String>,
}

fn override_parents(key: &str) -> impl Iterator<Item = (&str, &str)> {
    key.match_indices(':')
        .rev()
        .map(|(index, _)| (&key[..index], &key[index + 1..]))
        .take_while(|(parent, selector)| {
            !parent.is_empty() && BITBAKE_OVERRIDE_REGEX.is_match(selector)
        })
}

// BitBake reduces all active override variants together. Distinct scopes can collapse to the same
// key, so insertion order and replacement behavior are part of selection semantics.
fn select_override<'a>(
    registrations: &'a [OverrideRegistration],
    active_overrides: &IndexSet<String>,
) -> Option<&'a str> {
    let mut active: IndexMap<_, _> = registrations
        .iter()
        .filter(|entry| {
            entry
                .selector
                .iter()
                .all(|part| active_overrides.contains(part))
        })
        .map(|entry| (entry.selector.clone(), entry.key.as_str()))
        .collect();

    let mut selected = None;
    let mut modified = true;
    while modified {
        modified = false;

        for active_override in active_overrides {
            let scopes = active.keys().cloned().collect_vec();
            for scope in scopes {
                if scope.len() > 1 && scope.last() == Some(active_override) {
                    let Some(original_scope) = active.shift_remove(&scope) else {
                        continue;
                    };
                    let reduced_scope = scope
                        .iter()
                        .enumerate()
                        .filter(|(index, part)| *index == 0 || *part != active_override)
                        .map(|(_, part)| part)
                        .cloned()
                        .collect();
                    // IndexMap, like Python's dict, replaces an existing value without moving its
                    // key. A newly reduced key is appended instead.
                    active.insert(reduced_scope, original_scope);
                    modified = true;
                } else if scope.as_slice() == std::slice::from_ref(active_override)
                    && let Some(original_scope) = active.shift_remove(&scope)
                {
                    selected = Some(original_scope);
                }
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
            override_registrations: FxHashMap::default(),
            expand_state: RefCell::new(None),
            active_overrides: RefCell::new(None),
            inside_compute_overrides: RefCell::new(()),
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
            }
        }
    }

    pub fn dump<P: AsRef<Path>>(&self, path: P) {
        let mut f = File::create(path).unwrap();
        let output = format!("{:?}", Dot::with_config(&self.ds, &[]));
        f.write_all(output.as_bytes()).unwrap();
    }

    fn apply_removes(&self, input: &str, removes: &HashSet<String>) -> DataSmartResult<String> {
        // TODO only only content flag and if not parsing
        let mut expanded_removes = HashMap::new();
        for r in removes.iter() {
            expanded_removes.insert(
                r.clone(),
                self.expand(r)?
                    .split_whitespace()
                    .map(|v| v.to_string())
                    .collect::<Vec<_>>(),
            );
        }

        let mut val = String::new();
        for v in split_keep(&WHITESPACE_REGEX, input) {
            let mut skip = false;
            for r in removes.iter() {
                if expanded_removes.get(r).unwrap().contains(&v.to_string()) {
                    //parser.removes.as_mut().unwrap().insert(r.clone());
                    skip = true;
                }
            }
            if skip {
                continue;
            }
            val += v;
        }
        Ok(val)
    }

    #[tracing::instrument(skip(self), ret)]
    pub(crate) fn set_var_ex<T: Into<String> + Debug, S: Into<String> + Debug>(
        &mut self,
        var: T,
        value: S,
        parsing: bool,
        normal_operator: NormalOperator,
    ) -> DataSmartResult<Option<NodeIndex<DefaultIx>>> {
        let var = var.into();

        let Some(stmt_node) = parse_statement(&var, normal_operator, value.into()) else {
            return Ok(None);
        };
        let runtime_assignment =
            !parsing && stmt_node.resolved_operator() == Operator::Normal(NormalOperator::Assign);
        if runtime_assignment {
            self.clear_runtime_overrides(&var)?;
        }

        *self.active_overrides.get_mut() = None;
        self.register_overrides(&stmt_node.lhs.assignment_key());
        let base = stmt_node.lhs.var_base.clone();

        // Lookup variable base (stem) and create if it doesn't exist
        let var_entry = self
            .vars
            .entry(base.to_string())
            .or_insert_with(|| self.ds.add_node(Variable::new(base)));

        let statements = &mut self.ds[*var_entry].statements;
        if runtime_assignment {
            statements.retain(|stmt| {
                stmt.lhs.override_scope() != stmt_node.lhs.override_scope()
                    || stmt.resolved_operator() == Operator::Normal(NormalOperator::WeakDefault)
            });
        } else if normal_operator == NormalOperator::Assign {
            statements.retain(|stmt| {
                stmt.resolved_operator() != Operator::Normal(NormalOperator::Assign)
                    || stmt_node.lhs != stmt.lhs
            });
        }

        statements.push(stmt_node);

        Ok(Some(*var_entry))
    }

    fn clear_runtime_overrides(&mut self, key: &str) -> DataSmartResult<()> {
        let Some(registrations) = self.override_registrations.get(key) else {
            return Ok(());
        };

        self.compute_overrides()?;
        let active = self.active_overrides.get_mut().as_ref();
        let variants = registrations
            .iter()
            .filter(|entry| {
                active.is_some_and(|active| entry.selector.iter().all(|part| active.contains(part)))
            })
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
        self.set_var_ex(var, value, parsing, NormalOperator::Assign)
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn expand<S: AsRef<str> + Debug>(&self, value: S) -> DataSmartResult<String> {
        let value = value.as_ref();

        // |expand_state| is used to track which variables are accessed during an expansion, across
        // recursive calls to this method. The first (i.e. non-recursive) call to this method is
        // responsible for setting up and tearing down the state.

        // Create a scope guard that will clear out the expansion state upon scope exit
        let scope = guard((), |()| {
            RefCell::borrow_mut(&self.expand_state).take();
        });

        // Check if we are in the middle of recursion by seeing if the expand state exists yet
        {
            let mut s = RefCell::borrow_mut(&self.expand_state);
            if s.is_none() {
                // The expansion state doesn't exist yet, so create it
                *s = Some(ExpansionState::new());
            } else {
                // Expansion state exists; defuse scope guard - we are not responsible for the state
                ScopeGuard::into_inner(scope);
            }
        }

        let mut value = value.to_string();
        while value.contains("${") {
            //println!("{}EXPAND: {}", " ".repeat(level), value);
            let new_value = replace_all(
                &VAR_EXPANSION_REGEX,
                value.as_str(),
                |caps: &Captures| -> DataSmartResult<String> {
                    let match_str = caps.get(0).unwrap().as_str();
                    let referenced_var = &match_str[2..match_str.len() - 1];

                    //println!("{} expand: {}", " ".repeat(level), referenced_var);
                    {
                        let mut s = RefCell::borrow_mut(&self.expand_state);
                        let set = s.as_mut().unwrap();
                        if set.visited.contains(referenced_var) {
                            return Err(DataSmartError::RecursiveReferenceError {
                                var: referenced_var.to_string(),
                            }
                            .into());
                        } else {
                            set.visited.insert(referenced_var.to_string());
                        }
                    }

                    defer! {
                        let mut s = RefCell::borrow_mut(&self.expand_state);
                        let set = s.as_mut().unwrap();
                        set.visited.remove(referenced_var);
                    }

                    Ok(get_var!(self, referenced_var)?.unwrap_or_else(|| match_str.to_owned()))
                },
            )?;

            if value == new_value {
                break;
            }
            value = new_value.to_string();
        }

        Ok(value)
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn del_var<S: AsRef<str> + Debug>(&mut self, var: S) -> DataSmartResult<()> {
        let var = var.as_ref();
        let parsed = parse_variable(var);

        // In bitbake, delVar with an override operation doesn't work:
        //    d.delVar("TEST:append")
        // so calls like that have no effect.
        if matches!(parsed.kind, OverrideOperation { .. }) {
            return Ok(());
        }

        *self.active_overrides.get_mut() = None;
        self.unregister_overrides(var);

        let Some(var_index) = self.vars.get(&parsed.var_base).copied() else {
            return Ok(());
        };

        self.ds[var_index]
            .statements
            .retain(|stmt| stmt.lhs.override_scope() != parsed.override_scope());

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

        *self.active_overrides.get_mut() = None;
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
            .extract_if(.., |stmt| {
                stmt.lhs.override_scope() == old_parsed.override_scope()
            })
            .map(|mut stmt| {
                moved_assignment |= !stmt.is_override_operation();
                stmt.lhs = stmt
                    .lhs
                    .replace_assignment_prefix(&old_parsed, &new_parsed)
                    .unwrap();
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
        if moved_assignment && let Assignment { scope } = &new_parsed.kind {
            destination.statements.retain(|stmt| {
                !matches!(&stmt.lhs.kind, Assignment { scope: existing } if existing == scope)
            });
        }
        destination.statements.extend(statements_to_move);

        if old_var_index != new_var_index && old_is_empty {
            self.vars.remove(old_base);
            self.ds.remove_node(old_var_index);
        }

        Some(moved_assignment)
    }

    #[tracing::instrument(skip_all)]
    pub fn expand_keys(&mut self) -> DataSmartResult<Vec<String>> {
        let mut todolist = BTreeMap::new();
        for key in self.get_all_keys()? {
            if !key.contains("${") {
                continue;
            }

            let expanded = self.expand(&key)?;
            if key == expanded {
                continue;
            }

            todolist.insert(key, expanded);
        }

        let ret = todolist.keys().cloned().collect_vec();
        for (old, new) in todolist {
            eprintln!("rename {old} to {new}");
            self.rename_key(&old, &new, false);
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

        Ok(ret)
    }

    fn compute_overrides(&self) -> DataSmartResult<()> {
        let Ok(_computing) = self.inside_compute_overrides.try_borrow_mut() else {
            return Ok(());
        };
        if self.active_overrides.borrow().is_some() {
            return Ok(());
        }

        // A failed expansion must not leave a provisional override set cached.
        let pending = guard(&self.active_overrides, |active| {
            active.borrow_mut().take();
        });
        for _ in 0..10 {
            let overrides = get_var!(self, "OVERRIDES")?.unwrap_or_default();
            let next = split_filter_empty(&overrides, ":")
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
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn get_var<S: AsRef<str> + Debug>(
        &self,
        var: S,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<String>> {
        let var = var.as_ref();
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

        // TODO: only do this if needed, i.e. if any operations with overrides are present
        self.compute_overrides()?;

        let override_state = RefCell::borrow(&self.active_overrides);
        let empty_overrides = IndexSet::new();
        let override_state = override_state.as_ref().unwrap_or(&empty_overrides);

        let override_value = if let Some(registrations) = registrations.filter(|_| !parsing)
            && let Some(target) = select_override(registrations, override_state)
        {
            // The selected key may have active overrides of its own.
            self.get_var(target, false, false, no_weak_default)?
        } else {
            None
        };

        let var_suffix = parsed.override_scope();
        let statements = variable.map_or(&[][..], |variable| variable.statements.as_slice());
        let resolved_variable_operations: FifoHeap<ResolvedOperation> = statements
            .iter()
            .filter(|statement| statement.lhs.override_scope() == var_suffix)
            .filter(|statement| match &statement.lhs.kind {
                Assignment { .. } => override_value.is_none(),
                OverrideOperation { filter, .. } => !parsing && filter.is_subset(override_state),
            })
            .map(|stmt| ResolvedOperation { stmt })
            .collect();

        dbg!(&resolved_variable_operations);

        let mut operations = resolved_variable_operations.into_iter();

        #[derive(Debug)]
        enum RetValue {
            Eager(String),
            Default(String),
            WeakDefault(String),
        }

        impl From<RetValue> for String {
            fn from(value: RetValue) -> Self {
                match value {
                    RetValue::Eager(s) | RetValue::Default(s) | RetValue::WeakDefault(s) => s,
                }
            }
        }

        impl AsRef<str> for RetValue {
            fn as_ref(&self) -> &str {
                match self {
                    RetValue::Eager(s) | RetValue::Default(s) | RetValue::WeakDefault(s) => s,
                }
            }
        }

        let mut ret = if let Some(value) = override_value {
            RetValue::Eager(value)
        } else {
            let Some(start) = operations.next() else {
                return Ok(None);
            };
            let start = start.stmt;
            match start.resolved_operator() {
                Operator::Normal(NormalOperator::WeakDefault) => {
                    RetValue::WeakDefault(start.rhs.clone())
                }
                Operator::Normal(NormalOperator::PlusEqual) => {
                    RetValue::Eager(format!(" {}", start.rhs))
                }
                Operator::Normal(NormalOperator::EqualPlus) => {
                    RetValue::Eager(format!("{} ", start.rhs))
                }
                Operator::Override(OverrideOperator::Remove) => return Ok(None),
                _ => RetValue::Eager(start.rhs.clone()),
            }
        };

        eprintln!("start value for get {:?} = {:?} ", parsed, ret,);

        for op in operations {
            // Weak default is handled the same as assign - priority selection happened above
            match op.stmt.resolved_operator() {
                Operator::Normal(normal_operator) => match normal_operator {
                    NormalOperator::Assign => {
                        ret = RetValue::Eager(op.stmt.rhs.clone());
                    }
                    NormalOperator::WeakDefault => {
                        if !matches!(ret, RetValue::Eager(_)) {
                            ret = RetValue::WeakDefault(op.stmt.rhs.clone());
                        }
                    }
                    NormalOperator::DotEqual => {
                        if let RetValue::Eager(value) = &mut ret {
                            value.push_str(&op.stmt.rhs);
                        }
                    }
                    NormalOperator::EqualDot => {
                        if matches!(ret, RetValue::Eager(_)) {
                            ret = RetValue::Eager(format!("{}{}", op.stmt.rhs, ret.as_ref()));
                        }
                    }
                    NormalOperator::PlusEqual => {
                        if let RetValue::Eager(value) = &mut ret {
                            value.push(' ');
                            value.push_str(&op.stmt.rhs);
                        }
                    }
                    NormalOperator::EqualPlus => {
                        if matches!(ret, RetValue::Eager(_)) {
                            ret = RetValue::Eager(format!("{} {}", op.stmt.rhs, ret.as_ref()));
                        }
                    }
                    NormalOperator::Default => {
                        if matches!(ret, RetValue::WeakDefault(_)) {
                            ret = RetValue::Default(op.stmt.rhs.clone())
                        }
                    }
                },
                Operator::Override(override_operator) => match override_operator {
                    OverrideOperator::Remove => {
                        // TODO: aggregate all removes and do it in one shot?
                        let mut removes: HashSet<String> = HashSet::new();
                        removes.insert(op.stmt.rhs.clone());
                        let new_ret = self.apply_removes(ret.as_ref(), &removes)?;
                        ret = RetValue::Eager(new_ret);
                    }
                    OverrideOperator::Append => {
                        ret = RetValue::Eager(String::from(ret) + &op.stmt.rhs);
                    }
                    OverrideOperator::Prepend => {
                        ret = RetValue::Eager(format!("{}{}", op.stmt.rhs, ret.as_ref()));
                    }
                },
            }
        }

        if expand {
            return Ok(Some(self.expand(ret.as_ref())?));
        }

        Ok(Some(ret.into()))
    }

    pub fn get_all_keys(&self) -> DataSmartResult<Vec<String>> {
        self.compute_overrides()?;

        let override_state = RefCell::borrow(&self.active_overrides);
        let mut keys: HashSet<_> = self
            .ds
            .node_weights()
            .flat_map(|variable| &variable.statements)
            .map(|stmt| stmt.lhs.assignment_key())
            .collect();

        if let Some(active_overrides) = override_state.as_ref() {
            keys.extend(
                self.override_registrations
                    .iter()
                    .filter_map(|(key, registrations)| {
                        registrations
                            .iter()
                            .any(|entry| {
                                entry
                                    .selector
                                    .iter()
                                    .all(|part| active_overrides.contains(part))
                            })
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
