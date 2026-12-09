use crate::Value;
use fxhash::{FxHashMap, FxHashSet};
use petgraph::Direction::{Incoming, Outgoing};
use petgraph::graph::NodeIndex;
use petgraph::stable_graph::StableDiGraph;

#[derive(Clone, Copy)]
pub(super) enum Dependency<'a> {
    Variable(&'a str),
    VarFlag(&'a str, &'a str),
    ActiveOverrides,
}

#[derive(Debug)]
struct Observation {
    owner: NodeIndex,
    dependencies: FxHashSet<NodeIndex>,
}

#[derive(Debug)]
pub(super) struct ExpansionCache {
    // An outer None is a cache miss. A cached None means the lookup found no value.
    graph: StableDiGraph<Option<Option<Value>>, ()>,
    variables: FxHashMap<String, NodeIndex>,
    flags: FxHashMap<String, FxHashMap<String, NodeIndex>>,
    overrides: NodeIndex,
    observations: Vec<Observation>,
}

impl Default for ExpansionCache {
    fn default() -> Self {
        let mut graph = StableDiGraph::new();
        let overrides = graph.add_node(None);

        Self {
            graph,
            variables: FxHashMap::default(),
            flags: FxHashMap::default(),
            overrides,
            observations: Vec::new(),
        }
    }
}

impl ExpansionCache {
    pub(super) fn index(&self, key: Dependency<'_>) -> Option<NodeIndex> {
        match key {
            Dependency::Variable(var) => self.variables.get(var).copied(),
            Dependency::VarFlag(var, flag) => self.flags.get(var)?.get(flag).copied(),
            Dependency::ActiveOverrides => Some(self.overrides),
        }
    }

    pub(super) fn node(&mut self, key: Dependency<'_>) -> NodeIndex {
        if let Some(index) = self.index(key) {
            return index;
        }

        let index = self.graph.add_node(None);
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

    pub(super) fn value(&self, node: NodeIndex) -> Option<&Option<Value>> {
        self.graph[node].as_ref()
    }

    pub(super) fn store(&mut self, node: NodeIndex, value: Option<Value>) {
        self.graph[node] = Some(value);
    }

    pub(super) fn begin(&mut self, owner: NodeIndex) {
        self.observations.push(Observation {
            owner,
            dependencies: FxHashSet::default(),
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
            owner,
            dependencies,
        } = self.observations.pop().unwrap();
        if !success {
            return;
        }

        let mut edges = self.graph.neighbors_directed(owner, Outgoing).detach();
        while let Some(edge) = edges.next_edge(&self.graph) {
            self.graph.remove_edge(edge);
        }
        for dependency in dependencies {
            self.graph.add_edge(owner, dependency, ());
        }
    }

    /// Invalidate the input and its dependents. Return whether the active override set was reached.
    pub(super) fn invalidate(&mut self, key: Dependency<'_>) -> bool {
        let Some(index) = self.index(key) else {
            return false;
        };

        let mut pending = vec![index];
        let mut visited = FxHashSet::default();
        while let Some(node) = pending.pop() {
            if visited.insert(node) {
                self.graph[node] = None;
                pending.extend(self.graph.neighbors_directed(node, Incoming));
            }
        }
        visited.contains(&self.overrides)
    }
}
