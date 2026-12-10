//! A run's own folder and worktrees, and the revisions it compares. A run removes only what it
//! made: its own folder (with the worktrees in it), never a path that was there before.

use std::io;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::UNIX_EPOCH;

use crate::process::{ERROR, Failure, fail, git};

/// A revision: how the report names it, and its commit.
pub struct Revision {
    /// What the user gave, with the short hash when that was not one.
    pub label: String,
    /// The full commit hash.
    pub hash: String,
}

/// The commit `rev` names in `repo`, labelled by `rev` (and its short hash when `rev` is not
/// one); `which` (base, head) names it in the error.
pub fn resolve(which: &str, rev: &str, repo: &Path) -> Result<Revision, Failure> {
    let hash = git(
        repo,
        &[
            "rev-parse",
            "--verify",
            "--quiet",
            &format!("{rev}^{{commit}}"),
        ],
    )
    .or_else(|_| {
        fail(
            format!("{which} revision {rev:?} is not a commit here"),
            ERROR,
        )
    })?;
    let short = &hash[..hash.len().min(10)];
    let label = if rev.starts_with(short) {
        rev.to_owned()
    } else {
        format!("{rev} ({short})")
    };
    Ok(Revision { label, hash })
}

/// A session's own folder, and what removes it (with the worktrees in it) when the session
/// ends, unless asked to keep it. The folder exists only inside one, so a session that stops
/// early never leaves it behind.
pub struct Cleanup {
    repo: PathBuf,
    work: PathBuf,
    worktrees: Vec<PathBuf>,
    keep: bool,
}

impl Cleanup {
    /// Makes the session's folder (see `work_dir`) for the worktrees of `repo`.
    pub fn start(tool: &str, given: Option<&Path>, keep: bool, repo: &Path) -> io::Result<Cleanup> {
        Ok(Cleanup {
            repo: repo.to_owned(),
            work: work_dir(tool, given, keep)?,
            worktrees: Vec::new(),
            keep,
        })
    }

    /// The session's folder.
    pub fn work(&self) -> &Path {
        &self.work
    }
}

impl Drop for Cleanup {
    fn drop(&mut self) {
        if self.keep {
            return;
        }
        for wt in &self.worktrees {
            let _ = Command::new("git")
                .arg("-C")
                .arg(&self.repo)
                .args(["worktree", "remove", "--force"])
                .arg(wt)
                .output();
        }
        let _ = std::fs::remove_dir_all(&self.work);
    }
}

/// The folder a session puts its worktrees, builds and files in. With `--keep` and `--work`,
/// the given folder itself, so the next such run builds incrementally (nothing is removed); the
/// tool takes it only if it is empty or an earlier such run of the same tool took it (it leaves
/// `.<tool>-work` there), so it never writes over a user's files. Otherwise a new folder of the
/// session's own in it (`<tool>-<pid>-<nanoseconds>`) (or in the temp folder), which the cleanup
/// removes whole: what else is in the work folder is never touched.
fn work_dir(tool: &str, given: Option<&Path>, keep: bool) -> io::Result<PathBuf> {
    let dir = match given {
        Some(work) if keep => {
            take(tool, work)?;
            work.to_owned()
        }
        _ => {
            let parent = given.map_or_else(std::env::temp_dir, Path::to_owned);
            std::fs::create_dir_all(&parent)?;
            own_folder(&parent, tool)?
        }
    };
    Ok(dir.canonicalize().unwrap_or(dir))
}

/// Makes a new folder in `parent`, `<name>-<pid>-<nanoseconds>`, that was not there before:
/// what is in it is the caller's alone.
pub fn own_folder(parent: &Path, name: &str) -> io::Result<PathBuf> {
    loop {
        let nanos = std::time::SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_or(0, |d| d.as_nanos());
        let dir = parent.join(format!("{name}-{}-{nanos}", std::process::id()));
        // Fails if it is there, so a folder made a moment ago is never taken.
        match std::fs::create_dir(&dir) {
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists => continue,
            made => return made.map(|()| dir),
        }
    }
}

/// Takes `dir` as the tool's kept work folder: made, or empty, or marked by an earlier run.
fn take(tool: &str, dir: &Path) -> io::Result<()> {
    std::fs::create_dir_all(dir)?;
    let mark = dir.join(format!(".{tool}-work"));
    if mark.is_file() {
        return Ok(());
    }
    if std::fs::read_dir(dir)?.next().is_some() {
        return Err(io::Error::other(format!(
            "{} holds files {tool} did not make: with --keep, give --work an empty folder (or \
             one an earlier --keep run of {tool} used)",
            dir.display()
        )));
    }
    std::fs::write(
        mark,
        "made by a --keep run; its worktrees and builds are in this folder\n",
    )
}

/// How `worktree` treats a worktree that is already there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Checkout {
    /// Checks out over it as git allows: a change in it stops the run.
    Safe,
    /// Discards changes in it: for worktrees the tool itself changes (a `--keep` run's).
    Force,
}

/// Puts `worktree` at commit `hash`: checks it out there if it exists, else adds it to `repo`;
/// `cleanup` removes it at the end. A folder there that is not a worktree whose top is itself
/// is an error: git would act on the checkout around it.
pub fn worktree(
    repo: &Path,
    worktree: &Path,
    hash: &str,
    how: Checkout,
    cleanup: &mut Cleanup,
) -> Result<(), Failure> {
    if worktree.exists() {
        let top = git(worktree, &["rev-parse", "--show-toplevel"]).ok();
        let canon = |p: &Path| p.canonicalize().ok();
        if top.as_deref().map(Path::new).and_then(canon) != canon(worktree) {
            return fail(
                format!(
                    "{} is there but is not a worktree: remove it, or run `git worktree prune`",
                    worktree.display()
                ),
                ERROR,
            );
        }
        let mut args = vec!["checkout", "-q"];
        if how == Checkout::Force {
            args.push("--force");
        }
        args.extend(["--detach", hash]);
        git(worktree, &args)?;
    } else {
        git(
            repo,
            &[
                "worktree",
                "add",
                "-q",
                "--detach",
                &worktree.display().to_string(),
                hash,
            ],
        )?;
    }
    cleanup.worktrees.push(worktree.to_owned());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cleanup_leaves_what_was_in_the_work_folder() {
        let parent = std::env::temp_dir().join(format!("translate-ab-own-{}", std::process::id()));
        std::fs::create_dir_all(&parent).unwrap();
        std::fs::write(parent.join("base-user.txt"), "mine").unwrap();
        let dir = work_dir("translate-ab", Some(&parent), false).unwrap();
        std::fs::write(dir.join("base-translate-native"), "ours").unwrap();
        std::fs::create_dir_all(dir.join("target-base").join("release")).unwrap();
        drop(Cleanup {
            repo: dir.clone(),
            work: dir.clone(),
            worktrees: Vec::new(),
            keep: false,
        });
        let user = parent.join("base-user.txt").exists();
        let ours = dir.join("base-translate-native").exists() || dir.join("target-base").exists();
        let _ = std::fs::remove_dir_all(&parent);
        // What this run made is gone (positive control: cleanup ran).
        assert!(!ours);
        assert!(user, "the user's base-user.txt was removed");
    }

    /// A new folder in the temp folder, for one test.
    fn temp(name: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!("ab-common-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir.canonicalize().unwrap()
    }

    /// `--keep --work <dir>` takes the folder as the tool's own, to write in and never clean:
    /// only an empty one, or one an earlier such run took.
    #[test]
    fn a_kept_work_folder_holding_a_users_files_is_refused() {
        let users = temp("kept-users");
        std::fs::write(users.join("mine.txt"), "user data").unwrap();
        let refused = work_dir("translate-ab", Some(&users), true);
        let mine = std::fs::read_to_string(users.join("mine.txt"));
        let fresh = temp("kept-fresh");
        let first = work_dir("translate-ab", Some(&fresh), true);
        std::fs::write(fresh.join("base-translate-native"), "a build").unwrap();
        let again = work_dir("translate-ab", Some(&fresh), true);
        // Another tool's kept folder is not this one's.
        let other = work_dir("pipeline-ab", Some(&fresh), true);
        let _ = std::fs::remove_dir_all(&users);
        let _ = std::fs::remove_dir_all(&fresh);
        let e = refused.expect_err("a folder with a user's file was taken");
        assert!(e.to_string().contains(&users.display().to_string()), "{e}");
        assert_eq!(mine.unwrap(), "user data");
        // Positive controls: an empty folder is taken, and taken again by the next run.
        assert_eq!(first.unwrap(), fresh);
        assert_eq!(again.unwrap(), fresh);
        assert!(other.is_err());
    }

    /// Runs git in `dir` with a fixed identity, so the test needs no user configuration.
    fn git_in(dir: &Path, args: &[&str]) -> String {
        let id = [
            "-c",
            "user.name=t",
            "-c",
            "user.email=t@t",
            "-c",
            "commit.gpgsign=false",
        ];
        let all: Vec<&str> = id.iter().chain(args).copied().collect();
        git(dir, &all).ok().unwrap()
    }

    /// A folder where a worktree should be that is not one (removed from git's list, or a
    /// user's): git would act on the checkout it lies in, and `--force` discard its changes.
    #[test]
    fn a_folder_that_is_no_worktree_is_not_checked_out() {
        let dir = temp("not-a-worktree");
        let repo = dir.join("repo");
        std::fs::create_dir(&repo).unwrap();
        git_in(&repo, &["init", "-q"]);
        std::fs::write(repo.join("a.txt"), "committed").unwrap();
        git_in(&repo, &["add", "a.txt"]);
        git_in(&repo, &["commit", "-q", "-m", "t"]);
        let hash = git_in(&repo, &["rev-parse", "HEAD"]);
        std::fs::write(repo.join("a.txt"), "the user's change").unwrap();
        let mut cleanup = Cleanup {
            repo: repo.clone(),
            work: dir.join("unused"),
            worktrees: Vec::new(),
            keep: true,
        };
        let plain = repo.join("base-wt");
        std::fs::create_dir(&plain).unwrap();
        let got = worktree(&repo, &plain, &hash, Checkout::Force, &mut cleanup);
        let text = std::fs::read_to_string(repo.join("a.txt")).unwrap();
        // Positive control: a worktree of the session's is added, then checked out again.
        let real = dir.join("head-wt");
        let added = worktree(&repo, &real, &hash, Checkout::Safe, &mut cleanup);
        let again = worktree(&repo, &real, &hash, Checkout::Force, &mut cleanup);
        let _ = std::fs::remove_dir_all(&dir);
        assert_eq!(text, "the user's change");
        assert!(got.is_err(), "checked out in {}", plain.display());
        assert!(added.is_ok() && again.is_ok());
    }

    #[test]
    fn each_session_has_a_folder_of_its_own_unless_kept() {
        let parent = std::env::temp_dir().join(format!("translate-ab-dirs-{}", std::process::id()));
        let a = work_dir("translate-ab", Some(&parent), false).unwrap();
        let b = work_dir("translate-ab", Some(&parent), false).unwrap();
        let kept = work_dir("translate-ab", Some(&parent.join("kept")), true).unwrap();
        let parent = parent.canonicalize().unwrap();
        std::fs::remove_dir_all(&parent).unwrap();
        assert_ne!(a, b);
        assert!(a.starts_with(&parent) && a != parent, "{}", a.display());
        assert!(
            a.file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with("translate-ab-"),
            "{}",
            a.display()
        );
        assert_eq!(kept, parent.join("kept"));
    }
}
