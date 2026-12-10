use crate::Value;
use crate::variable_parser::ExactKey;
use petgraph::Direction::{Incoming, Outgoing};
use petgraph::graph::NodeIndex;
use petgraph::stable_graph::StableDiGraph;
use std::collections::{HashMap, HashSet};

/// Identifies a variable, flag, or the active override set in the expansion dependency graph.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(super) struct DependencyNodeIndex(NodeIndex);

#[derive(Debug)]
pub(super) struct ExpansionCache {
    // An outer None is a cache miss. A cached None means the lookup found no value.
    graph: StableDiGraph<Option<Option<Value>>, ()>,
    variables: HashMap<ExactKey, DependencyNodeIndex>,
    flags: HashMap<ExactKey, HashMap<String, DependencyNodeIndex>>,
    overrides: DependencyNodeIndex,
    observations: Vec<Observation>,
}

impl ExpansionCache {
    pub(super) fn node(&mut self, key: Dependency<'_>) -> DependencyNodeIndex {
        if let Some(index) = self.index(key) {
            return index;
        }

        let index = DependencyNodeIndex(self.graph.add_node(None));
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
        self.graph[node.0] = Some(value);
    }

    pub(super) fn begin(&mut self, owner: DependencyNodeIndex) {
        self.observations.push(Observation {
            owner,
            dependencies: HashSet::new(),
        });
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

    pub(super) fn finish(&mut self, success: bool) {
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

    /// Invalidate the input and its dependents. Return whether the active override set was reached.
    pub(super) fn invalidate(&mut self, key: Dependency<'_>) -> bool {
        let Some(index) = self.index(key) else {
            return false;
        };

        let mut pending = vec![index];
        let mut visited = HashSet::new();
        while let Some(node) = pending.pop() {
            if visited.insert(node) {
                self.graph[node.0] = None;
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

    pub(super) fn value(&self, node: DependencyNodeIndex) -> Option<&Option<Value>> {
        self.graph[node.0].as_ref()
    }
}

impl Default for ExpansionCache {
    fn default() -> Self {
        let mut graph = StableDiGraph::new();
        let overrides = DependencyNodeIndex(graph.add_node(None));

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
    ActiveOverrides,
}

#[derive(Debug)]
struct Observation {
    owner: DependencyNodeIndex,
    dependencies: HashSet<DependencyNodeIndex>,
}
