//! `shader-info`: what a larp revision's translator makes of the title's shader programs, one
//! JSON line each (`ab-protocol`'s `info`): the container's names and the stage of the program
//! the game translates, its loops in the translator's own IR with their caps, nesting and worst
//! case, whether the revision's loop budget applies, the rules by hash that name it, the
//! revision's replacement shader for it, and the SHA-256 of what `emit::translate` makes of it
//! under the settings asked for (the game's route, with its retries).
//!
//! The loops are those the lowering finds (`shader-info-core`'s `loops`), each capped as the
//! lowering caps it: larp's own `emit/counted.rs` says which loops count to a literal, the
//! revision's `Lower::iteration_limit` (read by `build.rs`) cuts the others. They are taken from
//! the program as the game's route builds it (`spill::build`, with the ray-query walks of
//! `emit::sites` substituted where it has them); the forms `emit` tries when that one does not
//! translate (without early-outs or skips, lane pairs) are not followed. `budgeted` follows the
//! budget's condition on the same program, with lane pairs taken for every program `WHOLE`
//! names for them on a 32-lane host.

use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::io::Write;
use std::path::Path;
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

use larp_game::sgd5;
use larp_shader::{
    Container, FourCC, HwStage, NativeProgram, ShaderError, emit, native_programs, spill,
};

#[allow(dead_code)]
mod json {
    include!("../../ab-protocol/src/json.rs");
}
#[allow(dead_code)]
mod info {
    include!("../../ab-protocol/src/info.rs");
}
#[allow(dead_code)]
mod loops {
    include!("../../shader-info-core/src/loops.rs");
}
#[allow(dead_code)]
mod settings {
    include!("../../shader-info-core/src/settings.rs");
}
#[allow(dead_code)]
mod sha256 {
    include!("../../shader-info-core/src/sha256.rs");
}
/// What `build.rs` read from the revision's sources.
mod revision {
    include!(concat!(env!("OUT_DIR"), "/revision.rs"));
}

/// larp's own `emit/counted.rs` (without its module docs), built against larp's public IR.
#[cfg(larp_counted)]
#[allow(dead_code)]
mod counted {
    include!(concat!(env!("OUT_DIR"), "/counted.rs"));
}
/// What `counted.rs` reaches through `crate::`.
#[allow(unused_imports)]
mod gfx10 {
    pub use larp_shader::gfx10::*;
}
#[allow(unused_imports)]
mod ir {
    pub use larp_shader::ir::*;
}
#[allow(dead_code)]
mod resource {
    /// larp's `resource::inline` for the integer constants, the only ones `counted.rs` asks for
    /// (it is private to larp's crate).
    pub fn inline(code: u8) -> Option<u32> {
        match code {
            128..=192 => Some(u32::from(code) - 128),
            193..=208 => Some((192 - i32::from(code)) as u32),
            _ => None,
        }
    }
}

use info::{Message, Program};
use settings::{Request, Select, Settings, Vendor};

/// A shader container in the file: as is, or packed in an SGD5 record.
enum Source<'a> {
    Raw(&'a [u8]),
    Packed(sgd5::Record<'a>),
}

impl Source<'_> {
    fn bytes(&self) -> Option<std::borrow::Cow<'_, [u8]>> {
        match self {
            Source::Raw(data) => Some(std::borrow::Cow::Borrowed(data)),
            Source::Packed(r) => r.unpack().map(std::borrow::Cow::Owned),
        }
    }

    fn name(&self) -> Option<&str> {
        match self {
            Source::Raw(_) => None,
            Source::Packed(r) => r.name,
        }
    }
}

/// The packed records of SGD5 data, and every container stored as is (as `translate-native`
/// and `larp translate` find them).
fn sources(data: &[u8]) -> Vec<Source<'_>> {
    let mut out: Vec<Source<'_>> = Vec::new();
    if sgd5::is_sgd5(data) {
        out.extend(sgd5::records(data).map(Source::Packed));
    }
    let raw = memchr::memmem::find_iter(data, b"DXBC").filter_map(|offset| {
        let size = Container::parse(&data[offset..]).ok()?.size;
        Some(Source::Raw(&data[offset..offset + size]))
    });
    out.extend(raw);
    out
}

fn fatal(message: &str) -> ! {
    eprintln!("shader-info: {message}");
    std::process::exit(2)
}

fn lock<T>(m: &Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    m.lock().unwrap_or_else(|e| e.into_inner())
}

/// `f` of each item, in their order, on `threads` threads.
fn in_parallel<T: Sync, R: Send>(
    threads: usize,
    items: &[T],
    f: impl Fn(&T) -> R + Sync,
) -> Vec<R> {
    let next = AtomicUsize::new(0);
    let done = Mutex::new(Vec::with_capacity(items.len()));
    std::thread::scope(|s| {
        for _ in 0..threads.min(items.len()) {
            s.spawn(|| {
                let mut mine = Vec::new();
                loop {
                    let i = next.fetch_add(1, Ordering::Relaxed);
                    let Some(item) = items.get(i) else { break };
                    mine.push((i, f(item)));
                }
                lock(&done).extend(mine);
            });
        }
    });
    let mut done = done.into_inner().unwrap_or_else(|e| e.into_inner());
    done.sort_unstable_by_key(|(i, _)| *i);
    done.into_iter().map(|(_, r)| r).collect()
}

/// The translator under the settings asked for; the settings as it then reports them. Runs
/// before any other thread: the two switches are read from the environment once.
fn apply(s: &Settings) -> info::Applied {
    emit::set_host_max_wave(s.wave);
    emit::set_host_nvidia(s.vendor == Vendor::Nvidia);
    #[cfg(larp_has_set_host_amd)]
    emit::set_host_amd(s.vendor == Vendor::Amd);
    #[cfg(larp_has_set_single_return)]
    emit::set_single_return(s.single_return);
    #[cfg(larp_has_set_host_point_loads)]
    emit::set_host_point_loads(s.point_loads);
    let word = |on: bool| if on { "1" } else { "0" };
    // SAFETY: no other thread runs yet, and nothing has read these variables.
    unsafe {
        std::env::set_var("LARP_LOOP_EXIT", word(s.loop_exit));
        std::env::set_var("LARP_JOIN_EDGES", word(s.join_edges));
    }
    #[cfg(larp_has_single_return)]
    let single_return = emit::single_return();
    #[cfg(not(larp_has_single_return))]
    let single_return = false;
    #[cfg(larp_has_host_point_loads)]
    let point_loads = emit::host_point_loads();
    #[cfg(not(larp_has_host_point_loads))]
    let point_loads = false;
    #[cfg(larp_has_loop_exit)]
    let loop_exit = emit::loop_exit();
    #[cfg(not(larp_has_loop_exit))]
    let loop_exit = false;
    #[cfg(larp_has_join_edges)]
    let join_edges = emit::join_edges();
    #[cfg(not(larp_has_join_edges))]
    let join_edges = false;
    info::Applied {
        wave: if emit::host_uses_wave32() { 32 } else { 64 },
        vendor: if emit::host_nvidia() {
            "nvidia"
        } else {
            s.vendor.word()
        },
        single_return,
        point_loads,
        loop_exit,
        join_edges,
    }
}

/// The settings the translator took differ from those asked for: a revision without one of
/// the switches. The run stops rather than report another translation.
fn refused(asked: &Settings, applied: &info::Applied) -> Option<String> {
    let want = info::Applied {
        wave: asked.wave,
        vendor: asked.vendor.word(),
        single_return: asked.single_return,
        point_loads: asked.point_loads,
        loop_exit: asked.loop_exit,
        join_edges: asked.join_edges,
    };
    (want != *applied).then(|| format!("this revision's translator does not take the settings asked for: asked {want:?}, took {applied:?}"))
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let request = settings::parse_request(&args).unwrap_or_else(|e| fatal(&e));
    let applied = apply(&request.settings);
    if let Some(e) = refused(&request.settings, &applied) {
        fatal(&e);
    }
    let replacements = read_replacements(&request.replacements);
    let data = std::fs::read(&request.shaders)
        .unwrap_or_else(|e| fatal(&format!("{}: {e}", request.shaders.display())));
    let all = sources(&data);
    let idents = in_parallel(request.jobs, &all, |s| {
        s.bytes()
            .map(|b| blake3::hash(&b).to_hex()[..16].to_owned())
    });
    // each distinct container: the first source with its bytes, and every name it has
    let mut found: BTreeMap<String, (usize, BTreeSet<String>)> = BTreeMap::new();
    for (i, ident) in idents.into_iter().enumerate() {
        let Some(hash) = ident else { continue };
        let entry = found.entry(hash).or_insert((i, BTreeSet::new()));
        if let Some(name) = all[i].name() {
            entry.1.insert(name.to_owned());
        }
    }
    let wanted: Vec<String> = match &request.select {
        Select::All => found.keys().cloned().collect(),
        Select::Hashes(hs) => {
            let mut seen = HashSet::new();
            hs.iter().filter(|h| seen.insert(*h)).cloned().collect()
        }
    };
    let out = std::io::stdout();
    let say = |m: &Message| {
        let mut o = out.lock();
        if writeln!(o, "{}", m.line())
            .and_then(|()| o.flush())
            .is_err()
        {
            // the reader is gone: nothing more to say
            std::process::exit(3);
        }
    };
    say(&Message::Hello(info::Hello {
        limits: revision::STAGE_LIMITS,
        loop_budget: revision::LOOP_BUDGET,
        counted_loops: cfg!(larp_counted),
        applied: applied.clone(),
    }));
    let reported = AtomicUsize::new(0);
    in_parallel(request.jobs, &wanted, |hash| {
        let message = match found.get(hash) {
            None => Message::Missing(hash.clone()),
            Some((at, names)) => {
                let bytes = all[*at]
                    .bytes()
                    .unwrap_or_else(|| fatal(&format!("{hash}: its record no longer unpacks")));
                reported.fetch_add(1, Ordering::Relaxed);
                Message::Program(describe(hash, names, &bytes, &replacements, &request))
            }
        };
        say(&message);
    });
    say(&Message::Done {
        programs: reported.into_inner() as u64,
        containers: found.len() as u64,
    });
}

/// The file names of the revision's `shaders/replace`, one per line.
fn read_replacements(path: &Path) -> HashSet<String> {
    let text = std::fs::read_to_string(path)
        .unwrap_or_else(|e| fatal(&format!("{}: {e}", path.display())));
    text.lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .map(str::to_owned)
        .collect()
}

/// The program the game translates of a container (`emit::translate` picks it): its first
/// vertex, pixel, compute or mesh program.
fn game_program(programs: Vec<NativeProgram>) -> Option<NativeProgram> {
    programs.into_iter().find(|p| {
        matches!(
            p.stage,
            HwStage::Vs | HwStage::Ps | HwStage::Cs | HwStage::Ms
        )
    })
}

/// A stage as the replacements and the reports name it.
fn stage_word(stage: HwStage) -> &'static str {
    match stage {
        HwStage::Vs => "vertex",
        HwStage::Ps => "pixel",
        HwStage::Cs => "compute",
        HwStage::Ms => "mesh",
        _ => "none",
    }
}

fn reason(e: ShaderError) -> String {
    match e {
        ShaderError::Unsupported { offset, what } => format!("unsupported at {offset:#x}: {what}"),
        e => e.to_string(),
    }
}

fn describe(
    hash: &str,
    names: &BTreeSet<String>,
    bytes: &[u8],
    replacements: &HashSet<String>,
    r: &Request,
) -> Program {
    let names: Vec<String> = names.iter().cloned().collect();
    let failed = |stage: &'static str, why: String| Program {
        hash: hash.to_owned(),
        names: names.clone(),
        stage,
        replaced: None,
        rules: Vec::new(),
        loops: Err(why.clone()),
        translation: Err(why),
    };
    let container = match Container::parse(bytes) {
        Ok(c) => c,
        Err(e) => return failed("none", reason(e)),
    };
    let Some(dxil) = container.part(FourCC::DXIL).map(|p| p.data) else {
        return failed("none", "no DXIL part (SM5 or older)".to_owned());
    };
    let native = match native_programs(dxil) {
        Ok(programs) => game_program(programs),
        Err(e) => return failed("none", reason(e)),
    };
    let Some(native) = native else {
        return failed(
            "none",
            "no vertex, pixel, compute or mesh program".to_owned(),
        );
    };
    let stage = stage_word(native.stage);
    let key = u64::from_str_radix(hash, 16).unwrap_or_else(|_| fatal(&format!("{hash}: not hex")));
    let code_key = {
        let h = blake3::hash(dxil);
        u64::from_be_bytes(h.as_bytes()[..8].try_into().expect("8 bytes"))
    };
    let rules = rules(key, code_key, &native, r.settings.wave == 32);
    let lane_pairs = r.settings.wave == 32
        && native.stage == HwStage::Cs
        && native.wave64
        && rules
            .iter()
            .any(|h| h.table == "WHOLE" && h.rule.as_deref() == Some("LanePairs"));
    let loops = spill::build(&native)
        .map_err(reason)
        .map(|p| emit::sites::substituted(&container, &native, &p).unwrap_or(p))
        .map(|p| loops_of(&p, native.stage, lane_pairs));
    let translation = emit::translate(container.raw)
        .map(|shader| info::Translation {
            dxil_sha256: sha256::sha256_hex(&shader.dxil),
            dxil_bytes: shader.dxil.len() as u64,
        })
        .map_err(reason);
    // the budget is in a translation only
    let loops = match (loops, &translation) {
        (Ok(l), Err(_)) => Ok(info::Loops {
            budgeted: l.budgeted.map(|_| false),
            ..l
        }),
        (l, _) => l,
    };
    let file = |ext: &str| format!("{hash}.{stage}.{ext}");
    let replaced = replacements
        .contains(&file("hlsl"))
        .then(|| info::Replaced {
            file: file("hlsl"),
            views: replacements.contains(&file("views")),
            interface: replacements.contains(&file("interface")),
        });
    Program {
        hash: hash.to_owned(),
        names,
        stage,
        replaced,
        rules,
        loops,
        translation,
    }
}

/// The rule tables that name the program: by its hash, its code's key, or its code as stored
/// (a `CODE` entry for 32-lane hosts only on such a host); and `emit::sites`' table.
fn rules(key: u64, code_key: u64, native: &NativeProgram, wave32: bool) -> Vec<info::RuleHit> {
    let code = (native.code.len() as u64, emit::code_key(&native.code));
    let mut hits = Vec::new();
    for (table, kind, entries) in revision::TABLES {
        for &(k, n, rule) in *entries {
            let hit = match kind {
                0 => k == key,
                1 => k == code_key,
                _ => (n, k) == code && (rule == "every host" || wave32),
            };
            if hit {
                hits.push(info::RuleHit {
                    table: (*table).to_owned(),
                    rule: (*kind == 0 && !rule.is_empty()).then(|| rule.to_owned()),
                });
                break;
            }
        }
    }
    #[cfg(larp_has_listed)]
    if emit::sites::listed(key) {
        hits.push(info::RuleHit {
            table: "SITES".to_owned(),
            rule: None,
        });
    }
    hits
}

/// The loops of `p` as the lowering caps them.
fn loops_of(p: &larp_shader::ir::Program, stage: HwStage, lane_pairs: bool) -> info::Loops {
    let succs: Vec<Vec<usize>> = p
        .blocks
        .iter()
        .map(|b| b.exit.successors().to_vec())
        .collect();
    let (pixel, vertex_mesh, compute) = revision::STAGE_LIMITS;
    let limit = match emit::loop_limit() {
        n if n != emit::DEFAULT_LOOP_LIMIT => n,
        _ => match stage {
            HwStage::Ps => pixel,
            HwStage::Cs => compute,
            _ => vertex_mesh,
        },
    };
    #[cfg(larp_counted)]
    let counted = counted::Counted::new(p);
    let nest = loops::find(&succs, |h, back| {
        #[cfg(larp_counted)]
        if let Some(n) = counted.passes(h, back) {
            return loops::Cap::Counted(n);
        }
        let _ = (h, back);
        loops::Cap::Limited(limit)
    });
    let count = |c: loops::Count| info::Count {
        value: c.value,
        saturated: c.saturated,
    };
    info::Loops {
        loops: nest
            .loops
            .iter()
            .enumerate()
            .map(|(i, l)| info::LoopFact {
                header: l.header,
                offset: p.blocks[l.header].offset,
                cap: l.cap.passes(),
                counted: matches!(l.cap, loops::Cap::Counted(_)),
                depth: l.depth,
                parent: l.parent.map(|o| nest.loops[o].header),
                blocks: l.blocks,
                chain: count(loops::chain(&nest, i)),
            })
            .collect(),
        worst_case: count(loops::worst_case(&nest)),
        all_loops: count(loops::all_loops(&nest)),
        budgeted: revision::LOOP_BUDGET
            .map(|_| stage == HwStage::Cs && !lane_pairs && loops::budget_nesting(&succs, &nest)),
    }
}
