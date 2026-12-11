use std::cell::RefCell;
use std::fmt::Debug;
use std::io::{BufRead, BufReader, Write};
use std::panic::catch_unwind;
use std::path::Path;
use std::process::{Child, ChildStdout, Command, Stdio};

use bytebraise_datasmart::errors::DataSmartResult;
use bytebraise_datasmart::evaluate::evaluate_assignments;
use bytebraise_datasmart::petgraph2::DataSmart;
use bytebraise_syntax::parser::try_parse_bitbake_from_str;
use proptest::prelude::*;
use proptest::sample::select;
use proptest::test_runner::{FileFailurePersistence, TestRunner};
use serde::{Deserialize, Serialize};

const FLAGS: &[&str] = &["doc", "note"];
const NAMES: &[&str] = &["A", "B", "A:a", "A:b", "A:a:b"];
const VALUES: &[&str] = &["", "x", " x x\t", " y ", "${SELECTOR}", "${MISSING}"];
const OVERRIDES: &[&str] = &["", "a", "b", "a:b", "b:a"];

#[derive(Debug, Serialize)]
struct Case {
    source: Option<String>,
    operations: Vec<Operation>,
}

#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Operation {
    SetVar {
        name: &'static str,
        value: &'static str,
        parsing: bool,
    },
    DelVar {
        name: &'static str,
    },
    SetFlag {
        name: &'static str,
        flag: &'static str,
        value: &'static str,
    },
    DelFlag {
        name: &'static str,
        flag: &'static str,
    },
    ReadVar {
        name: &'static str,
        expand: bool,
    },
    ReadFlag {
        name: &'static str,
        flag: &'static str,
        expand: bool,
    },
    ExpandKeys,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum Outcome {
    Completed(Vec<Observation>),
    Rejected,
    Panicked,
    EvaluationError,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum Observation {
    Done,
    Value(Option<String>),
    Error,
}

impl Operation {
    fn apply(&self, data: &mut DataSmart) -> DataSmartResult<Observation> {
        match *self {
            Self::SetVar {
                name,
                value,
                parsing,
            } => data.set_var(name, value, parsing)?,
            Self::DelVar { name } => data.del_var(name)?,
            Self::SetFlag { name, flag, value } => data.set_var_flag(name, flag, value),
            Self::DelFlag { name, flag } => data.del_var_flag(name, flag),
            Self::ReadVar { name, expand } => {
                return Ok(Observation::Value(
                    data.get_var(name, false, expand, false)?,
                ));
            }
            Self::ReadFlag { name, flag, expand } => {
                return Ok(Observation::Value(
                    data.get_var_flag(name, flag, expand, false)?,
                ));
            }
            Self::ExpandKeys => {
                data.expand_keys()?;
            }
        }

        Ok(Observation::Done)
    }
}

impl Case {
    fn evaluate(&self) -> Outcome {
        let mut data = DataSmart::new();

        if let Some(source) = &self.source {
            let root = match catch_unwind(|| try_parse_bitbake_from_str(source)) {
                Ok(Ok(root)) => root,
                Ok(Err(_)) => return Outcome::Rejected,
                Err(_) => return Outcome::Panicked,
            };

            if evaluate_assignments(&root, &mut data).is_err() {
                return Outcome::EvaluationError;
            }
        }

        Outcome::Completed(
            self.operations
                .iter()
                .map(|operation| operation.apply(&mut data).unwrap_or(Observation::Error))
                .collect(),
        )
    }
}

struct BitBake {
    process: Child,
    output: BufReader<ChildStdout>,
}

impl BitBake {
    fn start() -> Self {
        let crate_dir = Path::new(env!("CARGO_MANIFEST_DIR"));
        let checkout = crate_dir.join("../../target/bitbake");
        assert!(
            checkout.join("lib/bb/data_smart.py").is_file(),
            "run scripts/clone-bitbake.sh from the repository root first",
        );

        let mut process = Command::new("python3")
            .args(["-I", "-B"])
            .arg(crate_dir.join("tests/support/bitbake_reference.py"))
            .arg(checkout)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("start the BitBake reference with python3");

        Self {
            output: BufReader::new(process.stdout.take().expect("piped stdout")),
            process,
        }
    }

    fn evaluate(&mut self, case: &Case) -> Outcome {
        let input = self.process.stdin.as_mut().expect("piped stdin");
        serde_json::to_writer(&mut *input, case).expect("send case to BitBake");
        input.write_all(b"\n").expect("end BitBake request");

        let mut line = String::new();
        let read = self
            .output
            .read_line(&mut line)
            .expect("read BitBake response");
        assert_ne!(read, 0, "BitBake exited during case {case:?}");

        serde_json::from_str(&line).unwrap_or_else(|error| {
            panic!("invalid BitBake response {line:?}: {error}");
        })
    }
}

impl Drop for BitBake {
    fn drop(&mut self) {
        drop(self.process.stdin.take());
        let _ = self.process.wait();
    }
}

fn compare_cases<T: Debug>(
    strategy: impl Strategy<Value = T>,
    regressions: &'static str,
    make_case: impl Fn(T) -> Case,
) {
    let bitbake = RefCell::new(BitBake::start());
    let mut config = ProptestConfig::default();
    if config.failure_persistence.is_some() {
        config.failure_persistence = Some(Box::new(FileFailurePersistence::Direct(regressions)));
    }

    TestRunner::new(config)
        .run(&strategy, |input| {
            let case = make_case(input);
            let reference = bitbake.borrow_mut().evaluate(&case);
            match (case.evaluate(), reference) {
                (Outcome::Completed(actual), Outcome::Completed(expected)) => {
                    prop_assert_eq!(actual.len(), expected.len(), "observation count");
                    for (index, (actual, expected)) in actual.into_iter().zip(expected).enumerate()
                    {
                        prop_assert_eq!(
                            actual,
                            expected,
                            "step {} ({:?}), ByteBraise on the left and BitBake on the right",
                            index + 1,
                            case.operations[index],
                        );
                    }
                }
                (actual, expected) => prop_assert_eq!(
                    actual,
                    expected,
                    "assignment outcome, ByteBraise on the left and BitBake on the right",
                ),
            }
            Ok(())
        })
        .unwrap_or_else(|error| panic!("{error}"));
}

fn read_values() -> Vec<Operation> {
    let mut reads = Vec::new();
    for expand in [false, true] {
        for &name in NAMES {
            reads.push(Operation::ReadVar { name, expand });
        }
        for &flag in FLAGS {
            reads.push(Operation::ReadFlag {
                name: "A",
                flag,
                expand,
            });
        }
    }
    reads
}

#[test]
#[ignore = "requires a BitBake checkout from scripts/clone-bitbake.sh"]
fn assignment_syntax_matches_bitbake() {
    let strategy = (
        select(vec!["doc", "foo/bar", "foo@bar", "é", ""]),
        select(vec![" ", "\t", ""]),
        select(vec![
            "\"x\"",
            "'x'",
            "\"x\\\n y\"",
            "\"x\" # comment",
            "\"x",
            "x",
        ]),
    );

    compare_cases(
        strategy,
        concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../target/bitbake-syntax-regressions.txt"
        ),
        |(flag, space, value)| Case {
            source: Some(format!("A[{flag}]{space}={space}{value}\n")),
            operations: vec![Operation::ReadFlag {
                name: "A",
                flag,
                expand: false,
            }],
        },
    );
}

#[test]
#[ignore = "requires a BitBake checkout from scripts/clone-bitbake.sh"]
fn metadata_values_match_bitbake() {
    let key = select(vec![
        "A",
        "B",
        "A:a",
        "A:b",
        "A:a:b",
        "A:append",
        "A:prepend",
        "A:remove",
        "A:append:a",
        "A:a:append",
        "A:${SELECTOR}",
        "A:append:${selector}",
        "A[doc]",
        "A[note]",
    ]);
    let assignment = (
        key,
        select(vec!["=", "?=", "??=", ":=", "+=", "=+", ".=", "=."]),
        select(VALUES),
    );
    let strategy = (select(OVERRIDES), prop::collection::vec(assignment, 1..12));

    compare_cases(
        strategy,
        concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../target/bitbake-metadata-regressions.txt"
        ),
        |(overrides, assignments)| {
            let mut source =
                format!("OVERRIDES = \"{overrides}\"\nSELECTOR = \"a\"\nselector = \"a\"\n");
            for (key, operator, value) in assignments {
                source.push_str(&format!("{key} {operator} \"{value}\"\n"));
            }

            let mut operations = read_values();
            operations.push(Operation::ExpandKeys);
            operations.extend(read_values());
            Case {
                source: Some(source),
                operations,
            }
        },
    );
}

#[test]
#[ignore = "requires a BitBake checkout from scripts/clone-bitbake.sh"]
fn datastore_operations_match_bitbake() {
    let operation = prop_oneof![
        4 => (
            select(vec!["A", "B", "A:a", "A:b", "A:a:b", "A:append:a", "A:remove", "A:${SELECTOR}"]),
            select(VALUES),
            any::<bool>(),
        ).prop_map(|(name, value, parsing)| Operation::SetVar { name, value, parsing }),
        2 => select(OVERRIDES).prop_map(|value| Operation::SetVar { name: "SELECTOR", value, parsing: false }),
        2 => (select(NAMES), any::<bool>()).prop_map(|(name, expand)| Operation::ReadVar { name, expand }),
        2 => select(NAMES).prop_map(|name| Operation::DelVar { name }),
        2 => (select(NAMES), select(FLAGS), select(VALUES))
            .prop_map(|(name, flag, value)| Operation::SetFlag { name, flag, value }),
        2 => (select(NAMES), select(FLAGS), any::<bool>())
            .prop_map(|(name, flag, expand)| Operation::ReadFlag { name, flag, expand }),
        1 => (select(NAMES), select(FLAGS)).prop_map(|(name, flag)| Operation::DelFlag { name, flag }),
        1 => Just(()).prop_map(|()| Operation::ExpandKeys),
    ];
    compare_cases(
        prop::collection::vec(operation, 1..20),
        concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../target/bitbake-operations-regressions.txt"
        ),
        |steps| {
            let mut operations = vec![Operation::SetVar {
                name: "OVERRIDES",
                value: "${SELECTOR}",
                parsing: false,
            }];
            operations.extend(steps);
            operations.extend(read_values());

            Case {
                source: None,
                operations,
            }
        },
    );
}
