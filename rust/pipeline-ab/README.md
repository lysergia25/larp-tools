# pipeline-ab

Does a change make warm starts slower? `pipeline-ab` builds a bench of a base and a head
revision and, with each, makes the pipelines a warm start makes from the lists in a pipelines
folder, through larp-gpu's own path (`HostPipeline::new`: root signature, blob read,
`Create*PipelineState` with the blob as `CachedPSO`). It times each creation. No title runs.

For each side, a run starts from an empty blob store: pass 1 compiles and writes the blobs, and
passes 2 and later create from them. A warm start is fast only if the driver can use the blob's
own data. The tool reports, per pass:

- how many were loaded with a blob and how many were made without one;
- how many took over 100 and over 500 ms;
- the median, p90, max and sum of the creation times, and the wall time;
- the creations that took over 100 and 500 ms, grouped by how many static samplers they have.

The split by static samplers is there because of how a blob can fail to serve: under
vkd3d-proton on NVIDIA, a compiled pipeline holds the places the driver gave its static samplers,
and those places follow the order in which the process first met them. A blob then serves only a
later process that gives the same places, and the pipelines with many static samplers are the
ones that recompile.

With `--cross`, base writes the store and head creates from it. This is the upgrade case: a
player's blobs come from the old build, then the new build starts.

It is part of larp-tools' Rust workspace (`rust/`) and uses `ab-common` for what it shares with
translate-ab: children that Ctrl-C ends, the run's own folder and worktrees, and the cache of
built benches. It needs a pipelines folder from your own runs (never commit one) and a larp
checkout. Both revisions must have the pipeline code the bench uses (`created::read_listed` and
the others the tool checks for); for an older one, the tool says what it lacks and exits 125,
which `git bisect run` takes as a skip.

```sh
# From a larp checkout, on Linux (the bench is built for Windows and runs under Wine):
nix run .#pipeline-ab -- \
    --base main --head HEAD --pipelines /path/to/cache/pipelines --proton /path/to/GE-Proton
# The noise first: one revision on both sides (built once). Expect no difference beyond the spread.
... --base HEAD --head HEAD
# The upgrade: head creates from base's blobs; three passes show a one-time re-store.
... --passes 3 --cross
# Under `git bisect run`: exit 1 when head's last pass has more than 4 creations over 500 ms
... --fail-if-slow 4
```

## The report

The report is markdown, ready for a PR. Its headline is the last pass's creations over 500 ms,
for each repeat on each side. Head is called "lower in every repeat" or "higher in every repeat"
only when every repeat of head is on one side of every repeat of base; otherwise the result is
"within the repeats' spread" (with one repeat, nothing is judged). The summed creation time
follows as a change of the medians, not judged: a few repeats of a time are apart by chance, and
an A/A shows how far. Then comes a table per pass, and for each pass from blobs a table by static
samplers.

A list of counts shows each repeat's value. A time shows the median of the repeats, then their
range. Warnings at the top name anything that makes the numbers doubtful:

- the passes ran on different adapters, or one reported vendor 0;
- the two sides picked different pipelines from the lists;
- pass 1 loaded pipelines with a blob (its store was not empty);
- a pass after the first made pipelines without a blob;
- creations failed (a failure is timed like a creation, so a side that fails fast looks faster);
- blob writes were still queued when a pass ended;
- the driver's own cache was on.

An example, shortened (made-up numbers):

```
### pipeline-ab: `old (1a2b3c4d5e)` -> `new (5e4d3c2b1a)`

**Pass 2, creations over 500 ms:** base 0, 19, 0; head 19, 19, 19: within the repeats' spread.
**Pass 2, sum of creation times:** base 1.3 s (1.2 s - 75.1 s); head 78.6 s (77.9 s - 80.2 s) (+5946.1% by the medians).

#### Pass 2: creates from the blobs

| | base | head |
| --- | --- | --- |
| creations | 400, 400, 400 | 400, 400, 400 |
| loaded with a blob | 400, 400, 400 | 400, 400, 400 |
| made without a blob | 0, 0, 0 | 0, 0, 0 |
| over 500 ms | 0, 19, 0 | 19, 19, 19 |
| median | 1.1 ms (1.0 ms - 1.2 ms) | 1.1 ms (1.0 ms - 1.3 ms) |
...
| static samplers | pipelines | base over 100 ms | base over 500 ms | head over 100 ms | head over 500 ms |
| --- | --- | --- | --- | --- | --- |
| 0 | 240 | 0, 0, 0 | 0, 0, 0 | 0, 0, 0 | 0, 0, 0 |
| 6 | 31 | 0, 12, 0 | 0, 12, 0 | 12, 12, 12 | 12, 12, 12 |
```

One run proves nothing. Whether a creation from a blob is fast can depend on the order in which
the creation threads meet static samplers. That order is a race, so one build can be fast in
two repeats and slow in the third. Hence the default of 3 repeats, alternating which side goes
first, and the verdict that needs every repeat on one side. Run an A/A (`--base X --head X`)
before reading much into a difference.

## Quirks it handles, and what they mean for you

- **Each side writes its own blobs.** A player's blob store cannot be reused offline. Under
  vkd3d-proton the store's folder is named after the driver's cache UUID, and that differs
  between the game's process and the bench's, so every blob would be refused. So `--pipelines`
  is read only for its list files (`created-pipelines.bin`, `created-shaders.bin`,
  `drawn-pipelines.txt` and the others directly in the folder). Each run gets fresh copies of
  them, because the bench appends to them. Blob folders in it are never read.
- **The driver's own disk cache is off** by default (`--driver-cache off`). The tool sets
  `__GL_SHADER_DISK_CACHE=0` for NVIDIA and `MESA_SHADER_CACHE_DISABLE=true` for Mesa. Then a
  creation from a blob is fast only if the blob itself spares the driver its compile.
  `--driver-cache private` gives each side and repeat an empty folder of its own instead
  (`__GL_SHADER_DISK_CACHE_PATH` with `__GL_SHADER_DISK_CACHE_SKIP_CLEANUP=1`, and
  `MESA_SHADER_CACHE_DIR`), shared by its passes. Your own driver cache is never used. The Mesa
  variables are set but have not been tried (only NVIDIA has).
- **Under Wine, the bench runs with Proton's DXVK `dxgi.dll`, not Wine's.** Wine's builtin dxgi
  reports the adapter's vendor as 0, so larp's NVIDIA-only code (anything gated on `nvidia()`)
  does not run as it does in the game. The tool copies vkd3d-proton's `d3d12.dll` and
  `d3d12core.dll` and DXVK's `dxgi.dll` from `--proton` beside the bench. It sets
  `DXVK_ENABLE_NVAPI=1`, as Proton does for the game; with it, DXVK's dxgi reports an NVIDIA
  GPU's vendor `10de` (without it DXVK can report another vendor; that has not been tried). The
  report names the adapter each pass ran on and warns about vendor `0000`.
- **No display.** The tool unsets `DISPLAY` and `WAYLAND_DISPLAY`, so the bench opens nothing on
  your desktop. With no display, vkd3d-proton needs a Vulkan driver that offers
  `VK_EXT_headless_surface`. NVIDIA's does not. Add Mesa's lavapipe ICD to the loader's list, and
  the device is still your GPU (the report's adapter line shows which). Distributions install it
  with Mesa's Vulkan drivers, usually as `/usr/share/vulkan/icd.d/lvp_icd.x86_64.json`:

  ```sh
  export VK_ADD_DRIVER_FILES=/usr/share/vulkan/icd.d/lvp_icd.x86_64.json
  ```

- **A Wine prefix of its own**, made with `wineboot --init` in the run's folder and removed with
  it. Your `~/.wine` and the game's prefix are never used. The tool ends the prefix's
  `wineserver` after each pass, so each pass is a separate process, as each start of the game is.
  vkd3d-proton's own shader cache is off (`VKD3D_SHADER_CACHE_PATH=0`), and `VKD3D_CONFIG` is not
  passed on: larp sets what the game sets.
- **Replacement shaders are off** unless you pass `--shader-replace <folder>`, the same folder for
  both sides. A change to `shaders/` alone therefore shows nothing here. Other `LARP_*` settings
  in your environment reach the bench; the report names them, and standard error gives their
  values (a value can be a private path, and the report is meant for a PR).
- The bench copy is named `larp.exe`, as the game is, because drivers can pick settings by an
  executable's name.

## The bench, and why it is added to a worktree

The bench (`../adapters/pipeline-bench/pipeline_ab_bench.rs`) is an ignored test of larp-gpu,
not a program of this tool. To make the listed pipelines the way a warm start does, it needs
items larp does not export:

- private to `pipeline::make`: `Pending` with its shaders and its `made` cell, `computes()` and
  `left_out()`;
- crate-private: `created::read_listed` and `created::drawn`, `HostPipeline::new`, the blob
  counters (`blobs::LOADED`, `blobs::MADE`), `blobs::queued_writes` and `blobs::end`, and
  `host::host`.

The missing API is a public entry like "make these listed pipelines as a warm start does, and
report what each creation took and whether it was loaded with a blob". Until larp has one, the
tool writes the bench into a worktree of each revision (`crates/larp-gpu/src/pipeline/`) and
appends a four-line `#[cfg(test)] mod` declaration to `make.rs`. That is the whole overlay. It
is never committed, and your checkout is not touched.

Each side is built with
`cargo xwin test --release --locked --no-run -p larp-gpu --lib --target x86_64-pc-windows-msvc`
(on Windows, `cargo test` with the same flags), in a worktree of the revision, by the revision's
own lock file. On Linux it needs `cargo xwin` installed (`cargo install cargo-xwin`), which
fetches the Windows SDK on first use.
Both sides share one target folder (`--target-dir`, by default inside the run's folder), so the
second build only compiles larp's own crates.

## Cost

Measured on one Linux desktop with an NVIDIA GPU, with the defaults, the tool at `nice -n 10`:

- a bench build: 31 s with an empty target folder, 26 s for the second revision in the same
  target folder (only larp's crates compile again);
- the Wine prefix and the run folders: about 10 s per run;
- pass 1 (compiles everything): 32-46 s per process, of which the creations' wall time is
  24-35 s; each side's first pass also translates its shaders (untimed, about 3 s here, kept for
  its later passes);
- a pass from blobs: 7-9 s per process when the driver can use the blobs (the creations
  themselves take a quarter of a second; the rest is starting Wine and reading the lists), and
  21-30 s when some of them recompile (up to several seconds each);
- an A/A (default 3 repeats, 2 passes, bench cached): 4 min 25 s; an A/B with `--passes 3
  --cross`, one side built: 12 min 04 s.

Disk: the target folder about 350 MB, each bench about 14 MB, and in the run's folder a Wine
prefix of about 380 MB plus one copy of the lists per run (removed when its passes end, unless
`--keep`).

Built benches are kept (`--cache <dir>`, default `pipeline-ab` in your cache folder,
`--no-cache` to skip). The key is git's ids of what the bench is built from: `crates/`,
`locales/` (larp-core's build script reads it), `Cargo.toml`, `Cargo.lock`,
`rust-toolchain.toml` and `.cargo/config.toml`. The key also holds the bench's own source and
its declaration in `make.rs`, the cargo command line, and `RUSTFLAGS` with the other `CARGO_*`
build settings. A revision that changes none of them reuses the bench built for another. What is
installed is not in the key: after updating `cargo-xwin` or its SDK, run once with `--no-cache`.
Results are never cached: each run measures afresh. The cache keeps the 10 benches used last and
removes older ones; it removes only folders it wrote (named by the digest of the key file in
them), so a folder of yours in `--cache` stays.

## Linux and Windows

The tool runs on Linux and builds the bench for Windows. It runs the bench under Wine as
described above, which is how it was developed and measured (wine 11.23 with GE-Proton 11-16's
vkd3d-proton and DXVK). On a Windows host it builds with plain `cargo test` and runs the bench
natively with the system's D3D12. That path has not been run. The tool itself is built for Linux
only here; a Windows build of it is untested. On
Windows the tool sets no driver-cache variables, so `--driver-cache` has no effect there, and a
pass from blobs may be served by the driver's own cache.

## Files and cleanup

Each run puts its worktrees, builds, Wine prefix and copies in a new folder of its own,
`pipeline-ab-<pid>-<nanoseconds>` in `--work` (default: the temp folder). It names that folder
on start and removes it whole at the end, also when it stops early (a missing Proton, say).
Nothing else in `--work` is touched.

With `--keep` and `--work`, the tool uses `--work` itself and removes nothing, so the next such
run builds incrementally. It takes the folder only if it is empty or an earlier `--keep` run of
pipeline-ab took it (it leaves a `.pipeline-ab-work` file there): a folder holding anything else
is refused, so the tool never writes over your files. The blob stores and driver folders of each
run still start empty: every run keeps them in a new `stores-<pid>-<nanoseconds>` folder, which
`--keep` leaves for you to look at or delete. A worktree folder that is there but no longer a
worktree (after `git worktree prune`, say) stops the run rather than being checked out: git
would act on the checkout around it.

Ctrl-C and `kill` end the builds and passes the tool started, end the prefix's `wineserver`, and
remove its worktrees and folder (Unix). A second Ctrl-C, a `kill -9`, or any stop on Windows
leaves them behind: delete the folder it named and run `git worktree prune`.

A path the tool cannot use stops the run with an error naming it: a `--pipelines` folder without
`created-pipelines.bin`, a list file that cannot be read (a broken link, say), a missing Proton
DLL. A pass that fails, or that prints no result, stops the run with the end of the bench's
output, and the repeats done before it are not reported.
