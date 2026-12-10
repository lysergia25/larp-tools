use crate::json::{Json, or_null};

/// The protocol's version: `hello` says it, and the reader takes only its own.
pub const PROTOCOL: u64 = 1;

/// The settings a run translated under, as the translator reports them back.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Applied {
    pub wave: u32,
    /// `nvidia`, `amd` or `other`.
    pub vendor: &'static str,
    pub single_return: bool,
    pub point_loads: bool,
    pub loop_exit: bool,
    pub join_edges: bool,
}

/// The first line: what the revision does and the settings in force.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Hello {
    /// The iteration limit per stage: pixel, vertex or mesh, compute.
    pub limits: (u32, u32, u32),
    /// The loop budget, if the revision has one.
    pub loop_budget: Option<u32>,
    /// Whether loops that count to a literal keep their own count (`emit/counted.rs`).
    pub counted_loops: bool,
    pub applied: Applied,
}

/// A count that may have stopped at `u64::MAX`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Count {
    pub value: u64,
    pub saturated: bool,
}

/// One loop of a program.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoopFact {
    /// The header's block in the translator's IR, and the console code offset it starts at.
    pub header: usize,
    pub offset: usize,
    pub cap: u32,
    /// Whether the cap is the loop's own count (`count`) or the iteration limit (`limit`).
    pub counted: bool,
    pub depth: u32,
    /// The header block of the innermost loop around it.
    pub parent: Option<usize>,
    pub blocks: usize,
    /// The passes its header takes when every loop runs to its cap: its cap times those of
    /// the loops around it.
    pub chain: Count,
}

/// A program's loops.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Loops {
    pub loops: Vec<LoopFact>,
    pub worst_case: Count,
    pub all_loops: Count,
    /// Whether the loop budget applies; `None` where the revision has none.
    pub budgeted: Option<bool>,
}

/// What its translation gave.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Translation {
    pub dxil_sha256: String,
    pub dxil_bytes: u64,
}

/// A replacement shader of the revision for the program.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Replaced {
    /// `shaders/replace/<hash>.<stage>.hlsl`, the file name.
    pub file: String,
    /// Whether a `.views` file declares structure views beside it.
    pub views: bool,
    /// Whether an `.interface` file stands in for a translation's interface.
    pub interface: bool,
}

/// A rule by hash that names the program: the table, and the rule where the table says one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuleHit {
    pub table: String,
    pub rule: Option<String>,
}

/// One program asked for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Program {
    pub hash: String,
    /// The names the shader file gives its container, sorted (several records can hold the
    /// same bytes).
    pub names: Vec<String>,
    /// The stage of the program the game translates: `vertex`, `pixel`, `compute`, `mesh`, or
    /// `none` for a container without one.
    pub stage: &'static str,
    pub replaced: Option<Replaced>,
    pub rules: Vec<RuleHit>,
    pub loops: Result<Loops, String>,
    pub translation: Result<Translation, String>,
}

/// One line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Message {
    Hello(Hello),
    Program(Program),
    /// A hash asked for that no container in the file has.
    Missing(String),
    /// The last line: programs reported, and distinct containers in the file.
    Done {
        programs: u64,
        containers: u64,
    },
}

fn count(c: Count) -> Json {
    Json::Object(vec![
        ("value", Json::Number(c.value)),
        ("saturated", Json::Bool(c.saturated)),
    ])
}

fn result<T>(r: &Result<T, String>, ok: impl FnOnce(&T) -> Json) -> Json {
    match r {
        Ok(v) => Json::Object(vec![("ok", ok(v))]),
        Err(e) => Json::Object(vec![("error", Json::Text(e.clone()))]),
    }
}

fn text(s: &str) -> Json {
    Json::Text(s.to_owned())
}

impl Message {
    /// The line, without its line break.
    pub fn line(&self) -> String {
        self.json().render()
    }

    fn json(&self) -> Json {
        match self {
            Message::Hello(h) => Json::Object(vec![
                ("type", text("hello")),
                ("protocol", Json::Number(PROTOCOL)),
                ("adapter", text("shader-info")),
                (
                    "limits",
                    Json::Object(vec![
                        ("pixel", Json::Number(h.limits.0.into())),
                        ("vertex_mesh", Json::Number(h.limits.1.into())),
                        ("compute", Json::Number(h.limits.2.into())),
                    ]),
                ),
                (
                    "loop_budget",
                    or_null(h.loop_budget, |b| Json::Number(b.into())),
                ),
                ("counted_loops", Json::Bool(h.counted_loops)),
                (
                    "settings",
                    Json::Object(vec![
                        ("wave", Json::Number(h.applied.wave.into())),
                        ("vendor", text(h.applied.vendor)),
                        ("single_return", Json::Bool(h.applied.single_return)),
                        ("point_loads", Json::Bool(h.applied.point_loads)),
                        ("loop_exit", Json::Bool(h.applied.loop_exit)),
                        ("join_edges", Json::Bool(h.applied.join_edges)),
                    ]),
                ),
            ]),
            Message::Program(p) => Json::Object(vec![
                ("type", text("program")),
                ("hash", text(&p.hash)),
                (
                    "names",
                    Json::Array(p.names.iter().map(|n| text(n)).collect()),
                ),
                ("stage", text(p.stage)),
                (
                    "replaced",
                    or_null(p.replaced.as_ref(), |r| {
                        Json::Object(vec![
                            ("file", text(&r.file)),
                            ("views", Json::Bool(r.views)),
                            ("interface", Json::Bool(r.interface)),
                        ])
                    }),
                ),
                (
                    "rules",
                    Json::Array(
                        p.rules
                            .iter()
                            .map(|r| {
                                Json::Object(vec![
                                    ("table", text(&r.table)),
                                    ("rule", or_null(r.rule.as_deref(), text)),
                                ])
                            })
                            .collect(),
                    ),
                ),
                ("loops", result(&p.loops, loops)),
                (
                    "translation",
                    result(&p.translation, |t| {
                        Json::Object(vec![
                            ("dxil_sha256", text(&t.dxil_sha256)),
                            ("dxil_bytes", Json::Number(t.dxil_bytes)),
                        ])
                    }),
                ),
            ]),
            Message::Missing(hash) => {
                Json::Object(vec![("type", text("missing")), ("hash", text(hash))])
            }
            Message::Done {
                programs,
                containers,
            } => Json::Object(vec![
                ("type", text("done")),
                ("programs", Json::Number(*programs)),
                ("containers", Json::Number(*containers)),
            ]),
        }
    }
}

fn loops(l: &Loops) -> Json {
    Json::Object(vec![
        (
            "loops",
            Json::Array(
                l.loops
                    .iter()
                    .map(|f| {
                        Json::Object(vec![
                            ("header", Json::Number(f.header as u64)),
                            ("offset", Json::Number(f.offset as u64)),
                            ("cap", Json::Number(f.cap.into())),
                            ("capped_by", text(if f.counted { "count" } else { "limit" })),
                            ("depth", Json::Number(f.depth.into())),
                            ("parent", or_null(f.parent, |p| Json::Number(p as u64))),
                            ("blocks", Json::Number(f.blocks as u64)),
                            ("chain", count(f.chain)),
                        ])
                    })
                    .collect(),
            ),
        ),
        ("worst_case", count(l.worst_case)),
        ("all_loops", count(l.all_loops)),
        ("budgeted", or_null(l.budgeted, Json::Bool)),
    ])
}

#[cfg(test)]
mod tests {
    use super::*;

    /// One of every message and every shape of its parts, as in the shared fixture.
    fn every_shape() -> Vec<Message> {
        let applied = Applied {
            wave: 32,
            vendor: "nvidia",
            single_return: true,
            point_loads: true,
            loop_exit: false,
            join_edges: false,
        };
        let nest = Loops {
            loops: vec![
                LoopFact {
                    header: 3,
                    offset: 0x1a0,
                    cap: 4096,
                    counted: false,
                    depth: 0,
                    parent: None,
                    blocks: 9,
                    chain: Count {
                        value: 4096,
                        saturated: false,
                    },
                },
                LoopFact {
                    header: 5,
                    offset: 0x204,
                    cap: 16,
                    counted: true,
                    depth: 1,
                    parent: Some(3),
                    blocks: 2,
                    chain: Count {
                        value: 65536,
                        saturated: false,
                    },
                },
            ],
            worst_case: Count {
                value: 65536,
                saturated: false,
            },
            all_loops: Count {
                value: 69632,
                saturated: false,
            },
            budgeted: Some(false),
        };
        vec![
            Message::Hello(Hello {
                limits: (128, 256, 4096),
                loop_budget: Some(65536),
                counted_loops: true,
                applied: applied.clone(),
            }),
            Message::Hello(Hello {
                limits: (1024, 4096, 65536),
                loop_budget: None,
                counted_loops: false,
                applied: Applied {
                    wave: 64,
                    vendor: "amd",
                    single_return: false,
                    point_loads: false,
                    loop_exit: true,
                    join_edges: true,
                },
            }),
            Message::Program(Program {
                hash: "00112233aabbccdd".into(),
                names: vec!["CS_Example_Gather".into(), "CS_Example_Gather_Copy".into()],
                stage: "compute",
                replaced: None,
                rules: vec![
                    RuleHit {
                        table: "WHOLE".into(),
                        rule: Some("LanePairs".into()),
                    },
                    RuleHit {
                        table: "IDLE_LDS_READS".into(),
                        rule: None,
                    },
                ],
                loops: Ok(nest),
                translation: Ok(Translation {
                    dxil_sha256: "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                        .into(),
                    dxil_bytes: 5120,
                }),
            }),
            Message::Program(Program {
                hash: "ffeeddccbbaa9988".into(),
                names: vec![],
                stage: "pixel",
                replaced: Some(Replaced {
                    file: "ffeeddccbbaa9988.pixel.hlsl".into(),
                    views: false,
                    interface: true,
                }),
                rules: vec![],
                loops: Ok(Loops {
                    loops: vec![],
                    worst_case: Count {
                        value: 0,
                        saturated: false,
                    },
                    all_loops: Count {
                        value: u64::MAX,
                        saturated: true,
                    },
                    budgeted: None,
                }),
                translation: Err("emit: a \"quoted\" reason".into()),
            }),
            Message::Program(Program {
                hash: "0123456789abcdef".into(),
                names: vec!["VS_Example".into()],
                stage: "none",
                replaced: None,
                rules: vec![],
                loops: Err("no DXIL part".into()),
                translation: Err("no DXIL part".into()),
            }),
            Message::Missing("fedcba9876543210".into()),
            Message::Done {
                programs: 4,
                containers: 25731,
            },
        ]
    }

    const FIXTURE: &str = include_str!("../fixtures/shader-info.jsonl");

    #[test]
    fn the_lines_are_the_shared_fixtures() {
        let printed: Vec<String> = every_shape().iter().map(Message::line).collect();
        let fixture: Vec<&str> = FIXTURE.lines().collect();
        assert_eq!(printed, fixture);
    }

    /// Every message kind is in the fixture: a new one must be added there (and so to the
    /// reader's tests) before it is printed.
    #[test]
    fn the_fixture_has_every_message() {
        let kind = |m: &Message| match m {
            Message::Hello(_) => 0,
            Message::Program(_) => 1,
            Message::Missing(_) => 2,
            Message::Done { .. } => 3,
        };
        let mut seen: Vec<usize> = every_shape().iter().map(kind).collect();
        seen.dedup();
        assert_eq!(seen, [0, 1, 2, 3]);
    }
}
