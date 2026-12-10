use crate::Value;
use crate::errors::DataSmartResult;
use crate::variable_parser::ExactKey;
use petgraph::Direction::{Incoming, Outgoing};
use petgraph::graph::NodeIndex;
use petgraph::stable_graph::StableDiGraph;
use scopeguard::{ScopeGuard, guard};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};

#[derive(Debug)]
pub(super) struct ExpansionCache {
    graph: StableDiGraph<CacheEntry, ()>,
    variables: HashMap<ExactKey, DependencyNodeIndex>,
    flags: HashMap<ExactKey, HashMap<String, DependencyNodeIndex>>,
    overrides: DependencyNodeIndex,
    observations: Vec<Observation>,
}

impl ExpansionCache {
    /// Run `evaluate` and track the inputs it reads as dependencies of `owner`.
    ///
    /// On success, replace the node's outgoing edges with the observed dependencies.
    /// On error, discard the new observations. The guard holds the cell so nested
    /// reads can borrow the cache during evaluation.
    pub(super) fn observe_dependencies<T>(
        cache: &RefCell<Self>,
        owner: DependencyNodeIndex,
        evaluate: impl FnOnce() -> DataSmartResult<T>,
    ) -> DataSmartResult<T> {
        cache.borrow_mut().observations.push(Observation {
            owner,
            dependencies: HashSet::new(),
        });
        let observation = guard(cache, |cache| cache.borrow_mut().finish(false));
        let result = evaluate()?;
        ScopeGuard::into_inner(observation)
            .borrow_mut()
            .finish(true);
        Ok(result)
    }

    pub(super) fn observe(&mut self, key: Dependency<'_>) {
        if self.observations.is_empty() {
            return;
        }

        let dependency = self.node(key);
        let observation = self.observations.last_mut().unwrap();
        if observation.owner != dependency {
            observation.dependencies.insert(dependency);
        }
    }

    pub(super) fn node(&mut self, key: Dependency<'_>) -> DependencyNodeIndex {
        if let Some(index) = self.index(key) {
            return index;
        }

        let index = DependencyNodeIndex(self.graph.add_node(CacheEntry::Uncached));
        match key {
            Dependency::Variable(var) => {
                self.variables.insert(var.to_owned(), index);
            }
            Dependency::VarFlag(var, flag) => {
                self.flags
                    .entry(var.to_owned())
                    .or_default()
                    .insert(flag.to_owned(), index);
            }
            Dependency::ActiveOverrides => unreachable!(),
        }
        index
    }

    pub(super) fn store(&mut self, node: DependencyNodeIndex, value: Option<Value>) {
        self.graph[node.0] = CacheEntry::Cached(value);
    }

    /// Invalidate the input and its dependents. Return whether the active override set was reached.
    pub(super) fn invalidate(&mut self, key: Dependency<'_>) -> bool {
        let Some(index) = self.index(key) else {
            return false;
        };

        let mut pending = vec![index];
        let mut visited = HashSet::new();
        while let Some(node) = pending.pop() {
            if visited.insert(node) {
                self.graph[node.0] = CacheEntry::Uncached;
                pending.extend(
                    self.graph
                        .neighbors_directed(node.0, Incoming)
                        .map(DependencyNodeIndex),
                );
            }
        }
        visited.contains(&self.overrides)
    }

    pub(super) fn index(&self, key: Dependency<'_>) -> Option<DependencyNodeIndex> {
        match key {
            Dependency::Variable(var) => self.variables.get(var.as_str()).copied(),
            Dependency::VarFlag(var, flag) => self.flags.get(var.as_str())?.get(flag).copied(),
            Dependency::ActiveOverrides => Some(self.overrides),
        }
    }

    pub(super) fn entry(&self, node: DependencyNodeIndex) -> &CacheEntry {
        &self.graph[node.0]
    }

    fn finish(&mut self, success: bool) {
        let Observation {
            owner: DependencyNodeIndex(owner),
            dependencies,
        } = self.observations.pop().unwrap();
        if !success {
            return;
        }

        let mut edges = self.graph.neighbors_directed(owner, Outgoing).detach();
        while let Some(edge) = edges.next_edge(&self.graph) {
            self.graph.remove_edge(edge);
        }
        for DependencyNodeIndex(dependency) in dependencies {
            self.graph.add_edge(owner, dependency, ());
        }
    }
}

impl Default for ExpansionCache {
    fn default() -> Self {
        let mut graph = StableDiGraph::new();
        let overrides = DependencyNodeIndex(graph.add_node(CacheEntry::Uncached));

        Self {
            graph,
            variables: HashMap::new(),
            flags: HashMap::new(),
            overrides,
            observations: Vec::new(),
        }
    }
}

#[derive(Clone, Copy)]
pub(super) enum Dependency<'a> {
    Variable(ExactKey<&'a str>),
    VarFlag(ExactKey<&'a str>, &'a str),
    /// The computed, ordered override set used by override-sensitive reads.
    /// This node depends on the `OVERRIDES` variable node and any other inputs
    /// read while the set stabilizes.
    ActiveOverrides,
}

/// Identifies a variable, flag, or the active override set in the expansion dependency graph.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(super) struct DependencyNodeIndex(NodeIndex);

#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) enum CacheEntry {
    /// A new or invalidated node with no cached lookup.
    Uncached,
    /// A completed lookup, including the absence of a value.
    Cached(Option<Value>),
}

#[derive(Debug)]
struct Observation {
    owner: DependencyNodeIndex,
    dependencies: HashSet<DependencyNodeIndex>,
}
