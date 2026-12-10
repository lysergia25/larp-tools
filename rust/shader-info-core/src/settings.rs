use std::path::PathBuf;

/// The host GPU's vendor, as the translator is told it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Vendor {
    Nvidia,
    Amd,
    Other,
}

impl Vendor {
    pub fn word(self) -> &'static str {
        match self {
            Vendor::Nvidia => "nvidia",
            Vendor::Amd => "amd",
            Vendor::Other => "other",
        }
    }
}

/// The translator's settings for a run: what the game sets when it makes its host device
/// (`larp-gpu`'s `host.rs`), and the two switches it reads from the environment.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Settings {
    /// The widest wave the host runs: 32 or 64 (`emit::set_host_max_wave`).
    pub wave: u32,
    pub vendor: Vendor,
    /// One return block (`emit::set_single_return`; the game sets it under Wine).
    pub single_return: bool,
    /// Point samples read as texel loads (`emit::set_host_point_loads`).
    pub point_loads: bool,
    /// `LARP_LOOP_EXIT`.
    pub loop_exit: bool,
    /// `LARP_JOIN_EDGES`.
    pub join_edges: bool,
}

/// Which programs a run reports.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Select {
    All,
    /// By their 16 hex digits, in the order asked.
    Hashes(Vec<String>),
}

/// A run's command line, read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Request {
    /// The title's shader file.
    pub shaders: PathBuf,
    /// The revision's replacement shaders: one file name of `shaders/replace` per line.
    pub replacements: PathBuf,
    pub jobs: usize,
    pub select: Select,
    pub settings: Settings,
}

pub const USAGE: &str = "usage: shader-info --shaders FILE --replacements FILE --jobs N \
     --wave 32|64 --vendor nvidia|amd|other --single-return on|off --point-loads on|off \
     --loop-exit on|off --join-edges on|off (--all | --hash HEX16...)";

/// Reads the command line (without the program's name).
pub fn parse_request(args: &[String]) -> Result<Request, String> {
    let mut shaders = None;
    let mut replacements = None;
    let mut jobs = None;
    let mut all = false;
    let mut hashes = Vec::new();
    let mut wave = None;
    let mut vendor = None;
    let mut single_return = None;
    let mut point_loads = None;
    let mut loop_exit = None;
    let mut join_edges = None;
    let mut it = args.iter();
    while let Some(flag) = it.next() {
        let mut value = || {
            it.next()
                .map(String::as_str)
                .ok_or_else(|| format!("{flag}: give a value"))
        };
        match flag.as_str() {
            "--shaders" => shaders = Some(PathBuf::from(value()?)),
            "--replacements" => replacements = Some(PathBuf::from(value()?)),
            "--jobs" => jobs = Some(number(flag, value()?)?),
            "--all" => all = true,
            "--hash" => hashes.push(hash(value()?)?),
            "--wave" => {
                wave = Some(match value()? {
                    "32" => 32,
                    "64" => 64,
                    other => return Err(format!("--wave: 32 or 64, not {other}")),
                })
            }
            "--vendor" => {
                vendor = Some(match value()? {
                    "nvidia" => Vendor::Nvidia,
                    "amd" => Vendor::Amd,
                    "other" => Vendor::Other,
                    other => return Err(format!("--vendor: nvidia, amd or other, not {other}")),
                })
            }
            "--single-return" => single_return = Some(on_off(flag, value()?)?),
            "--point-loads" => point_loads = Some(on_off(flag, value()?)?),
            "--loop-exit" => loop_exit = Some(on_off(flag, value()?)?),
            "--join-edges" => join_edges = Some(on_off(flag, value()?)?),
            other => return Err(format!("unknown argument {other}; {USAGE}")),
        }
    }
    let need = |what: &str| format!("give {what}; {USAGE}");
    let select = match (all, hashes.is_empty()) {
        (true, true) => Select::All,
        (false, false) => Select::Hashes(hashes),
        (true, false) => return Err("give --all or --hash, not both".to_owned()),
        (false, true) => return Err(need("--all or --hash")),
    };
    let jobs = jobs.ok_or_else(|| need("--jobs"))?;
    if jobs == 0 {
        return Err("--jobs: at least 1".to_owned());
    }
    Ok(Request {
        shaders: shaders.ok_or_else(|| need("--shaders"))?,
        replacements: replacements.ok_or_else(|| need("--replacements"))?,
        jobs,
        select,
        settings: Settings {
            wave: wave.ok_or_else(|| need("--wave"))?,
            vendor: vendor.ok_or_else(|| need("--vendor"))?,
            single_return: single_return.ok_or_else(|| need("--single-return"))?,
            point_loads: point_loads.ok_or_else(|| need("--point-loads"))?,
            loop_exit: loop_exit.ok_or_else(|| need("--loop-exit"))?,
            join_edges: join_edges.ok_or_else(|| need("--join-edges"))?,
        },
    })
}

fn number(flag: &str, raw: &str) -> Result<usize, String> {
    raw.parse()
        .map_err(|_| format!("{flag}: a whole number, not {raw}"))
}

fn on_off(flag: &str, raw: &str) -> Result<bool, String> {
    match raw {
        "on" => Ok(true),
        "off" => Ok(false),
        other => Err(format!("{flag}: on or off, not {other}")),
    }
}

/// A program's hash: 16 lower-case hex digits.
fn hash(raw: &str) -> Result<String, String> {
    if raw.len() == 16 && raw.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f')) {
        Ok(raw.to_owned())
    } else {
        Err(format!("--hash: 16 lower-case hex digits, not {raw}"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn args(s: &str) -> Vec<String> {
        s.split_whitespace().map(str::to_owned).collect()
    }

    const SETTINGS: &str = "--wave 32 --vendor nvidia --single-return on --point-loads on \
                            --loop-exit off --join-edges off";

    #[test]
    fn a_full_line_reads() {
        let r = parse_request(&args(&format!(
            "--shaders s.rpf --replacements r.txt --jobs 16 {SETTINGS} \
             --hash 3b471c122be79b3e --hash 9146291b38ea9ce1"
        )))
        .unwrap();
        assert_eq!(r.jobs, 16);
        assert_eq!(
            r.select,
            Select::Hashes(vec!["3b471c122be79b3e".into(), "9146291b38ea9ce1".into()])
        );
        assert_eq!(
            r.settings,
            Settings {
                wave: 32,
                vendor: Vendor::Nvidia,
                single_return: true,
                point_loads: true,
                loop_exit: false,
                join_edges: false,
            }
        );
        let all = parse_request(&args(&format!(
            "--shaders s --replacements r --jobs 1 --all {SETTINGS}"
        )))
        .unwrap();
        assert_eq!(all.select, Select::All);
    }

    #[test]
    fn every_setting_is_required() {
        let base = format!("--shaders s --replacements r --jobs 1 --all {SETTINGS}");
        assert!(parse_request(&args(&base)).is_ok());
        for flag in [
            "--wave",
            "--vendor",
            "--single-return",
            "--point-loads",
            "--loop-exit",
            "--join-edges",
        ] {
            let without: Vec<String> = {
                let a = args(&base);
                let at = a.iter().position(|x| x == flag).unwrap();
                a.iter()
                    .enumerate()
                    .filter(|(i, _)| *i != at && *i != at + 1)
                    .map(|(_, x)| x.clone())
                    .collect()
            };
            let e = parse_request(&without).unwrap_err();
            assert!(e.contains(flag), "{flag}: {e}");
        }
    }

    #[test]
    fn bad_values_are_named() {
        let line = |extra: &str| {
            parse_request(&args(&format!(
                "--shaders s --replacements r --jobs 1 {SETTINGS} {extra}"
            )))
        };
        assert!(
            line("--hash 3B471C122BE79B3E")
                .unwrap_err()
                .contains("--hash")
        );
        assert!(line("--hash 3b47").unwrap_err().contains("--hash"));
        assert!(
            line("--all --hash 3b471c122be79b3e")
                .unwrap_err()
                .contains("not both")
        );
        assert!(line("").unwrap_err().contains("--all or --hash"));
        assert!(line("--all --wave 48").unwrap_err().contains("--wave"));
        assert!(line("--all --bogus").unwrap_err().contains("--bogus"));
        assert!(
            parse_request(&args(&format!(
                "--shaders s --replacements r --jobs 0 --all {SETTINGS}"
            )))
            .unwrap_err()
            .contains("--jobs")
        );
    }
}
