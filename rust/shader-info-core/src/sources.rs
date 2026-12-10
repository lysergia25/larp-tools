/// The lowering's file, from the crate's `src`.
pub const LOWER_RS: &str = "emit/lower.rs";
/// The rule tables' file, from the crate's `src`; its tables are files beside it.
pub const BY_HASH_RS: &str = "emit/by_hash.rs";

/// A loop's cut-off per stage (`Lower::iteration_limit`), when no override names one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StageLimits {
    pub pixel: u32,
    /// Vertex and mesh programs (and any other stage without compute threads).
    pub vertex_mesh: u32,
    pub compute: u32,
}

/// How a table's entries name a program (`by_hash`'s module notes).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeyKind {
    /// The program's own hash: BLAKE3 of the container, its first 8 bytes.
    Hash,
    /// The key of its `DXIL` part: BLAKE3 of the part, its first 8 bytes ([`TABLE_BY_CODE`]).
    CodeKey,
    /// The length and FNV-1a of its GFX10 code as stored (`Code` entries), and whether the
    /// entry holds on every host or only on one of 32-lane waves.
    Code,
}

/// The one table keyed by the `DXIL` part's key.
pub const TABLE_BY_CODE: &str = "TABLE";

/// One entry of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Entry {
    /// A key, with the rule it names where the table says one (`WHOLE`'s `Rule::*`).
    Key(u64, Option<String>),
    /// `Code { len, fnv, .. every_host }`.
    Code {
        len: u64,
        fnv: u64,
        every_host: bool,
    },
}

/// One rule table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Table {
    /// The constant's name in `by_hash.rs`.
    pub name: String,
    pub kind: KeyKind,
    pub entries: Vec<Entry>,
}

/// What [`revision_facts`] reads.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Facts {
    pub limits: StageLimits,
    pub budget: Option<u32>,
    pub tables: Vec<Table>,
}

/// The facts of the revision whose `crates/larp-shader/src` files `read` gives (by path below
/// `src`).
pub fn revision_facts(read: impl Fn(&str) -> Option<String>) -> Result<Facts, String> {
    let lower = read(LOWER_RS).ok_or_else(|| format!("no {LOWER_RS}"))?;
    let by_hash = read(BY_HASH_RS).ok_or_else(|| format!("no {BY_HASH_RS}"))?;
    Ok(Facts {
        limits: stage_limits(&lower)?,
        budget: loop_budget(&lower)?,
        tables: rule_tables(&by_hash, |file| read(&format!("emit/{file}")))?,
    })
}

/// A Rust integer literal (`0x1f_00`, `4_096`) or a shift of two (`1 << 12`).
fn number(text: &str) -> Option<u64> {
    let t = text.trim();
    if let Some((a, b)) = t.split_once("<<") {
        let (a, b) = (number(a)?, number(b)?);
        return a.checked_shl(u32::try_from(b).ok()?);
    }
    let digits: String = t.chars().filter(|&c| c != '_').collect();
    match digits.strip_prefix("0x") {
        Some(hex) => u64::from_str_radix(hex, 16).ok(),
        None => digits.parse().ok(),
    }
}

/// Text with spaces and line breaks removed, for comparing code across formatting.
fn squeezed(text: &str) -> String {
    text.chars().filter(|c| !c.is_whitespace()).collect()
}

/// The body of `fn <name>` up to its closing brace.
fn function<'a>(text: &'a str, name: &str) -> Option<&'a str> {
    let start = text.find(&format!("fn {name}("))?;
    let open = start + text[start..].find('{')?;
    let mut depth = 0usize;
    for (i, c) in text[open..].char_indices() {
        match c {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    return Some(&text[open..open + i + 1]);
                }
            }
            _ => {}
        }
    }
    None
}

/// The guards `Lower::iteration_limit` takes per stage, as `squeezed` text.
const PIXEL_GUARD: &str = "LOOP_LIMITifself.s.pixel";
const VERTEX_MESH_GUARD: &str = "LOOP_LIMITifself.s.mesh.is_some()||self.s.threads.is_none()";
const COMPUTE_ARM: &str = "LOOP_LIMIT";

/// `Lower::iteration_limit`'s limits: the `match super::loop_limit()` arms for the default
/// limit, by stage, then `named => named` for an override.
pub fn stage_limits(lower: &str) -> Result<StageLimits, String> {
    let body = function(lower, "iteration_limit").ok_or("no fn iteration_limit in the lowering")?;
    let code = squeezed(&uncommented(body));
    let arms_text = code
        .split_once("matchsuper::loop_limit(){")
        .and_then(|(_, rest)| rest.split_once('}'))
        .map(|(arms, _)| arms)
        .ok_or("iteration_limit: no match on super::loop_limit()")?;
    let arms: Vec<(&str, &str)> = arms_text
        .split(',')
        .filter_map(|arm| arm.split_once("=>"))
        .collect();
    let arm = |guard: &str| {
        arms.iter()
            .find(|(g, _)| *g == guard)
            .and_then(|(_, v)| number(v))
            .and_then(|v| u32::try_from(v).ok())
            .ok_or_else(|| format!("iteration_limit: no arm `{guard} => <number>`"))
    };
    if !arms
        .iter()
        .any(|(g, v)| *g == "named" && v.starts_with("named"))
    {
        return Err("iteration_limit: no arm `named => named`".to_owned());
    }
    let known = [PIXEL_GUARD, VERTEX_MESH_GUARD, COMPUTE_ARM, "named"];
    if let Some((g, _)) = arms.iter().find(|(g, _)| !known.contains(g)) {
        return Err(format!(
            "iteration_limit: an arm this reader does not know: `{g}`"
        ));
    }
    Ok(StageLimits {
        pixel: arm(PIXEL_GUARD)?,
        vertex_mesh: arm(VERTEX_MESH_GUARD)?,
        compute: arm(COMPUTE_ARM)?,
    })
}

/// The condition the budget branch gives a program's loops a shared budget under, `squeezed`.
const BUDGETED: &str = "self.budgeted=!self.s.pixel&&self.s.mesh.is_none()&&self.s.threads.is_some()\
                        &&!LANE_PAIRS.get()&&self.nested_limits();";

/// `LOOP_BUDGET` (`user01/shader-loop-budget`), if the revision has it; then the condition
/// it applies under must read as [`BUDGETED`].
pub fn loop_budget(lower: &str) -> Result<Option<u32>, String> {
    let Some(at) = lower.find("const LOOP_BUDGET: u32 =") else {
        return Ok(None);
    };
    let rest = &lower[at + "const LOOP_BUDGET: u32 =".len()..];
    let value = rest
        .split_once(';')
        .and_then(|(v, _)| number(v))
        .and_then(|v| u32::try_from(v).ok())
        .ok_or("LOOP_BUDGET: not a number this reader knows")?;
    let code = squeezed(lower);
    let start = code
        .find("self.budgeted=")
        .ok_or("LOOP_BUDGET without `self.budgeted = ...`")?;
    let end = start + code[start..].find(';').ok_or("self.budgeted: no end")? + 1;
    if code[start..end] != *BUDGETED {
        return Err(format!(
            "LOOP_BUDGET applies under a condition this reader does not know: {}",
            &code[start..end]
        ));
    }
    Ok(Some(value))
}

/// `text` without `//` comments (outside string literals).
fn uncommented(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for line in text.lines() {
        let mut in_string = false;
        let mut prev = '\0';
        let mut cut = line.len();
        for (i, c) in line.char_indices() {
            match c {
                '"' if prev != '\\' => in_string = !in_string,
                '/' if !in_string && prev == '/' => {
                    cut = i - 1;
                    break;
                }
                _ => {}
            }
            prev = c;
        }
        out.push_str(&line[..cut]);
        out.push('\n');
    }
    out
}

/// The integer literals of `text`, in order.
fn literals(text: &str) -> Vec<u64> {
    let mut out = Vec::new();
    let b = text.as_bytes();
    let mut i = 0;
    while i < b.len() {
        let starts = b[i].is_ascii_digit()
            && (i == 0 || !(b[i - 1].is_ascii_alphanumeric() || b[i - 1] == b'_'));
        if !starts {
            i += 1;
            continue;
        }
        let mut j = i;
        while j < b.len() && (b[j].is_ascii_alphanumeric() || b[j] == b'_') {
            j += 1;
        }
        if let Some(n) = number(&text[i..j]) {
            out.push(n);
        }
        i = j;
    }
    out
}

/// The entries of a table file whose entries are tuples: each tuple's first literal, with the
/// `Rule::*` it names, if any.
fn tuple_entries(text: &str) -> Result<Vec<Entry>, String> {
    let mut entries = Vec::new();
    let mut depth = 0usize;
    let mut in_string = false;
    let mut start = None;
    let mut prev = '\0';
    for (i, c) in text.char_indices() {
        if in_string {
            if c == '"' && prev != '\\' {
                in_string = false;
            }
            prev = c;
            continue;
        }
        match c {
            '"' => in_string = true,
            '[' | '(' | '{' => {
                if c == '(' && depth == 1 {
                    start = Some(i + 1);
                }
                depth += 1;
            }
            ']' | ')' | '}' => {
                depth = depth.checked_sub(1).ok_or("unbalanced brackets")?;
                if c == ')' && depth == 1 {
                    let s = start.take().ok_or("a tuple's end without its start")?;
                    let tuple = &text[s..i];
                    let key = *literals(tuple.split(',').next().unwrap_or(""))
                        .first()
                        .ok_or_else(|| format!("an entry without a key: ({})", tuple.trim()))?;
                    let rule = tuple.split("Rule::").nth(1).map(|r| {
                        r.chars()
                            .take_while(|c| c.is_alphanumeric() || *c == '_')
                            .collect()
                    });
                    entries.push(Entry::Key(key, rule));
                }
            }
            _ => {}
        }
        prev = c;
    }
    Ok(entries)
}

/// The `Code { len, fnv, .. every_host }` entries of `by_hash/code.rs`.
fn code_entries(text: &str) -> Result<Vec<Entry>, String> {
    let squeezed = squeezed(text);
    let mut entries = Vec::new();
    for part in squeezed.split("Code{").skip(1) {
        let field = |name: &str| {
            part.split(&format!("{name}:"))
                .nth(1)
                .map(|v| v.split([',', '}']).next().unwrap_or(""))
                .ok_or_else(|| format!("a Code entry without {name}"))
        };
        let len = number(field("len")?).ok_or("Code: len is not a number")?;
        let fnv = number(field("fnv")?).ok_or("Code: fnv is not a number")?;
        let every_host = match field("every_host")? {
            "true" => true,
            "false" => false,
            other => return Err(format!("Code: every_host is {other}")),
        };
        entries.push(Entry::Code {
            len,
            fnv,
            every_host,
        });
    }
    Ok(entries)
}

/// The rule tables `by_hash.rs` includes (`const NAME: TYPE = include!("by_hash/FILE");`), each
/// read from its file (`read` by the path below `emit/`). Tables of code words (`&[u32]`) are no
/// keys and are left out; a table of a type this reader does not know is an error.
pub fn rule_tables(
    by_hash: &str,
    read: impl Fn(&str) -> Option<String>,
) -> Result<Vec<Table>, String> {
    let mut tables = Vec::new();
    for line in by_hash.lines() {
        let line = line.trim();
        let Some((decl, include)) = line.split_once("= include!(\"") else {
            continue;
        };
        let Some(decl) = decl.split("const ").nth(1) else {
            continue;
        };
        let Some((name, ty)) = decl.split_once(':') else {
            continue;
        };
        let (name, ty) = (name.trim().to_owned(), squeezed(ty));
        let file = include
            .split('"')
            .next()
            .filter(|f| f.starts_with("by_hash/"))
            .ok_or_else(|| format!("{name}: not a by_hash/ file"))?;
        let text = uncommented(&read(file).ok_or_else(|| format!("{name}: no {file}"))?);
        let (kind, entries) = match ty.as_str() {
            "&[u32]" => continue,
            "&[u64]" => (
                KeyKind::Hash,
                literals(&text)
                    .into_iter()
                    .map(|k| Entry::Key(k, None))
                    .collect(),
            ),
            "&[Code]" => (KeyKind::Code, code_entries(&text)?),
            _ if ty.starts_with("&[(u64,") => {
                let kind = if name == TABLE_BY_CODE {
                    KeyKind::CodeKey
                } else {
                    KeyKind::Hash
                };
                (
                    kind,
                    tuple_entries(&text).map_err(|e| format!("{name}: {e}"))?,
                )
            }
            other => {
                return Err(format!(
                    "{name}: a table of {other}, which this reader does not know"
                ));
            }
        };
        if entries.is_empty() {
            return Err(format!("{name}: no entries read from {file}"));
        }
        tables.push(Table {
            name,
            kind,
            entries,
        });
    }
    if tables.is_empty() {
        return Err("by_hash.rs includes no rule table".to_owned());
    }
    Ok(tables)
}

/// The facts as Rust constants, for the adapter to `include!`.
pub fn render(f: &Facts) -> String {
    let mut out = String::new();
    out.push_str(&format!(
        "/// `Lower::iteration_limit`: pixel, vertex or mesh, compute.\n\
         pub const STAGE_LIMITS: (u32, u32, u32) = ({}, {}, {});\n",
        f.limits.pixel, f.limits.vertex_mesh, f.limits.compute
    ));
    out.push_str(&format!(
        "/// `LOOP_BUDGET`, if the revision has it.\npub const LOOP_BUDGET: Option<u32> = {:?};\n",
        f.budget
    ));
    out.push_str("/// The rule tables: name, how keyed (0 hash, 1 code key, 2 code), entries.\n");
    out.push_str("pub const TABLES: &[(&str, u8, &[(u64, u64, &str)])] = &[\n");
    for t in &f.tables {
        let kind = match t.kind {
            KeyKind::Hash => 0,
            KeyKind::CodeKey => 1,
            KeyKind::Code => 2,
        };
        out.push_str(&format!("    ({:?}, {kind}, &[", t.name));
        for e in &t.entries {
            match e {
                Entry::Key(k, rule) => out.push_str(&format!(
                    "({k:#x}, 0, {:?}), ",
                    rule.as_deref().unwrap_or("")
                )),
                Entry::Code {
                    len,
                    fnv,
                    every_host,
                } => out.push_str(&format!(
                    "({fnv:#x}, {len}, {:?}), ",
                    if *every_host { "every host" } else { "wave32" }
                )),
            }
        }
        out.push_str("]),\n");
    }
    out.push_str("];\n");
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    const LOWER: &str = r#"
    /// The iteration limit of this program's loops, as a constant.
    fn iteration_limit(&mut self) -> V {
        // a comment => with an arrow, 1 << 30
        let limit = match super::loop_limit() {
            LOOP_LIMIT if self.s.pixel => 1 << 7,
            LOOP_LIMIT if self.s.mesh.is_some() || self.s.threads.is_none() => 1 << 8,
            LOOP_LIMIT => 1 << 12,
            named => named,
        };
        self.s.m.i32(limit)
    }
    "#;

    #[test]
    fn the_stage_limits_are_read() {
        assert_eq!(
            stage_limits(LOWER).unwrap(),
            StageLimits {
                pixel: 128,
                vertex_mesh: 256,
                compute: 4096
            }
        );
        // an older revision's numbers
        let old = LOWER
            .replace("1 << 7", "1_024")
            .replace("1 << 12", "0x1_0000");
        assert_eq!(
            stage_limits(&old).unwrap(),
            StageLimits {
                pixel: 1024,
                vertex_mesh: 256,
                compute: 65536
            }
        );
    }

    #[test]
    fn limits_of_another_shape_are_refused() {
        assert!(
            stage_limits("fn other() {}")
                .unwrap_err()
                .contains("iteration_limit")
        );
        let guard = LOWER.replace("self.s.pixel", "self.s.pixel && self.s.quads");
        assert!(stage_limits(&guard).unwrap_err().contains("does not know"));
        let no_override = LOWER.replace("named => named,", "");
        assert!(stage_limits(&no_override).unwrap_err().contains("named"));
    }

    const BUDGET: &str = r#"
    pub(super) const LOOP_BUDGET: u32 = 1 << 16;
        self.budgeted = !self.s.pixel
            && self.s.mesh.is_none()
            && self.s.threads.is_some()
            && !LANE_PAIRS.get()
            && self.nested_limits();
    "#;

    #[test]
    fn the_budget_is_read_with_its_condition() {
        assert_eq!(loop_budget(BUDGET).unwrap(), Some(65536));
        assert_eq!(loop_budget(LOWER).unwrap(), None);
        let other = BUDGET.replace("&& !LANE_PAIRS.get()", "");
        assert!(loop_budget(&other).unwrap_err().contains("condition"));
        assert!(loop_budget("const LOOP_BUDGET: u32 = BIG;").is_err());
    }

    const BY_HASH: &str = r#"
pub(crate) const CODE: &[Code] = include!("by_hash/code.rs");
const DEFRAG_SCAN: &[u32] = include!("by_hash/defrag_scan.rs");
const TABLE: &[(u64, &str, Rules)] = include!("by_hash/rules.rs");
const WHOLE: &[(u64, Rule)] = include!("by_hash/whole.rs");
const ALIKE: &[u64] = include!("by_hash/alike.rs");
const OWN_BARRIERS: &[(u64, u32)] = include!("by_hash/own_barriers.rs");
"#;

    fn files(name: &str) -> Option<String> {
        Some(
            match name {
                "by_hash/code.rs" => {
                    "{ const X: &[u32] = &[0xBE81_0380, // s_mov\n 7];\n &[\n Code { len: 2_048, fnv: 0xaa_bb, from: 0x10, to: 0x20, words: X, every_host: false },\n Code {\n len: 64,\n fnv: 0x5,\n from: 0,\n to: 4,\n words: &[1],\n every_host: true,\n },\n] }"
                }
                "by_hash/defrag_scan.rs" => "&[0xBF8C_C07F]",
                "by_hash/rules.rs" => {
                    "&[\n (\n 0xcdbe_f7a4_c5a6_bfb2,\n \"2da4beb386509b77 CS_Name (0x10)\",\n Rules { swizzle_exec: true, unread: &[Unread { join: 0x40, from: 0x30, regs: &[] }] },\n ),\n]"
                }
                "by_hash/whole.rs" => {
                    "&[\n (0x804b342cb4b9d1e9, Rule::LanePairs),\n (0x65de113e23fa4fdd, Rule::WaveWide), // CS_X (0x99)\n]"
                }
                "by_hash/alike.rs" => "&[\n 0x0a5d_4f90_47b3_dce4, // CS_A (1, 2)\n 0xa53a_7977_fe76_2268,\n]",
                "by_hash/own_barriers.rs" => "&[\n (0x6b82_bc7d_2201_6cb5, 8187),\n]",
                _ => return None,
            }
            .to_owned(),
        )
    }

    #[test]
    fn the_tables_are_read_by_their_types() {
        let tables = rule_tables(BY_HASH, files).unwrap();
        let names: Vec<&str> = tables.iter().map(|t| t.name.as_str()).collect();
        assert_eq!(names, ["CODE", "TABLE", "WHOLE", "ALIKE", "OWN_BARRIERS"]);
        assert_eq!(
            tables[0].entries,
            [
                Entry::Code {
                    len: 2048,
                    fnv: 0xaabb,
                    every_host: false
                },
                Entry::Code {
                    len: 64,
                    fnv: 5,
                    every_host: true
                }
            ]
        );
        assert_eq!(tables[1].kind, KeyKind::CodeKey);
        // the first literal of the tuple only: not the offsets in the name or the rules
        assert_eq!(tables[1].entries, [Entry::Key(0xcdbe_f7a4_c5a6_bfb2, None)]);
        assert_eq!(
            tables[2].entries,
            [
                Entry::Key(0x804b342cb4b9d1e9, Some("LanePairs".into())),
                Entry::Key(0x65de113e23fa4fdd, Some("WaveWide".into()))
            ]
        );
        // comments' numbers are not keys
        assert_eq!(
            tables[3].entries,
            [
                Entry::Key(0x0a5d_4f90_47b3_dce4, None),
                Entry::Key(0xa53a_7977_fe76_2268, None)
            ]
        );
        assert_eq!(tables[4].entries, [Entry::Key(0x6b82_bc7d_2201_6cb5, None)]);
        assert!(
            tables
                .iter()
                .all(|t| t.kind != KeyKind::CodeKey || t.name == "TABLE")
        );
    }

    #[test]
    fn an_unknown_table_or_a_missing_file_is_named() {
        let odd = format!("{BY_HASH}const NEW: &[(u32, u64)] = include!(\"by_hash/new.rs\");\n");
        assert!(rule_tables(&odd, files).unwrap_err().contains("NEW"));
        let missing = format!("{BY_HASH}const GONE: &[u64] = include!(\"by_hash/gone.rs\");\n");
        assert!(
            rule_tables(&missing, files)
                .unwrap_err()
                .contains("gone.rs")
        );
        let empty = |name: &str| {
            if name == "by_hash/alike.rs" {
                Some("&[]".to_owned())
            } else {
                files(name)
            }
        };
        assert!(rule_tables(BY_HASH, empty).unwrap_err().contains("ALIKE"));
    }

    #[test]
    fn the_constants_render_as_rust() {
        let facts = Facts {
            limits: StageLimits {
                pixel: 128,
                vertex_mesh: 256,
                compute: 4096,
            },
            budget: Some(65536),
            tables: rule_tables(BY_HASH, files).unwrap(),
        };
        let text = render(&facts);
        assert!(text.contains("pub const STAGE_LIMITS: (u32, u32, u32) = (128, 256, 4096);"));
        assert!(text.contains("pub const LOOP_BUDGET: Option<u32> = Some(65536);"));
        assert!(text.contains("(\"WHOLE\", 0, &[(0x804b342cb4b9d1e9, 0, \"LanePairs\"), "));
        assert!(text.contains(
            "(\"CODE\", 2, &[(0xaabb, 2048, \"wave32\"), (0x5, 64, \"every host\"), ]),"
        ));
        assert!(text.contains("(\"TABLE\", 1, &[(0xcdbef7a4c5a6bfb2, 0, \"\"), ]),"));
    }
}
