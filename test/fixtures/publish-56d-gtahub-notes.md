## LarpCity `v1.3.1-linux-rc.3` + extra changes: Linux / Proton (unofficial)

**Fixes a GPU hang on NVIDIA cards under Wine/Proton.** The hang froze the screen and ended in a crash. It was seen during big explosions and some cutscenes. The ray-tracing structure builds now wait for the position copies before them.

If this hang hit you before, the kernel log shows it as `Xid 109 ... CTX SWITCH TIMEOUT` (check with `journalctl -k`). Please report whether this build fixes it for you.

> [!WARNING]
> **Not tested locally yet.** This build passed its automated tests and builds, but has not been run locally yet. If you want a build known to work, use the official [LarpCity v1.3.1-linux-rc.3](https://git.gtahub.st/gamingwithhomie69/larpcity/releases/tag/v1.3.1-linux-rc.3) instead. If something goes wrong, go back as described under "Going back" below.

> - **Unofficial build.** It is not made or supported by the LarpCity team, so please do not report problems with it to them. Official LarpCity builds come only from https://git.gtahub.st/gamingwithhomie69/larpcity/releases.
> - **Built on [LarpCity v1.3.1-linux-rc.3](https://git.gtahub.st/gamingwithhomie69/larpcity/releases/tag/v1.3.1-linux-rc.3).** You need that release installed first.
> - **Shader cache:** the first start after updating rebuilds the shader cache. It is slow, but only once.
> - **Download:** `larp-unofficial-v1.3.1-linux-rc.3.20261210T053921Z-UPDATE.zip`, an UPDATE zip: extract it into the folder that *contains* your `Larp` folder.

### What's in it

- Built on [LarpCity v1.3.1-linux-rc.3](https://git.gtahub.st/gamingwithhomie69/larpcity/releases/tag/v1.3.1-linux-rc.3)
- extra change: pipeline blobs: a deferred compute pipeline is passed over while warming
- [LarpCity main at 3fe1d518](https://git.gtahub.st/gamingwithhomie69/larpcity/commit/3fe1d518fb04ec29c7967679f766e3a02a74249d) (2026-12-09), adding [65 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...3fe1d518fb04ec29c7967679f766e3a02a74249d) to the base release
- [LarpCity linux-test at 0e4e63e7](https://git.gtahub.st/gamingwithhomie69/larpcity/commit/0e4e63e7840d6c9b8295ee5db2a9418e63a4a427) (2026-12-09), adding [3 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...0e4e63e7840d6c9b8295ee5db2a9418e63a4a427) to the base release
- extra change: Docs: Screen Blanking once in play's docs/linux.md (play)
- [#3445](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3445) fix(gpu): one static-sampler order on Windows and Wine, one list, one blob-name path, adding [4 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...35ec62ab3ee8c5bd6292d330020725db4bedc83a) to the base release
- [#3431](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3431) fix(gpu/samplers): list the title's last two static samplers, adding [7 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...7c7c932f2d7e9e248cf6b6d0f73c25a10d338491) to the base release
- [#3824](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3824) linux: skip an old proton-cachyos on RADV by its version file, not its folder name
- [#3518](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3518) fix(gpu/blobs): guard GetCachedBlob pointers and slice lengths, with hardening from this fork ([1 commit](https://git.gtahub.st/Lysergia/larpcity/compare/0551737bc842e88dd879d45842f8d64db0671aec...d2e98e4e4d4fcda2e4b4723f56fbdf483c31ad92)), adding [3 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...d2e98e4e4d4fcda2e4b4723f56fbdf483c31ad92) to the base release
- [#2253](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/2253) perf(gpu): start copy-queue uploads ahead of texture_send in Host::submit, with hardening from this fork ([7 commits](https://git.gtahub.st/Lysergia/larpcity/compare/f58f891c04f59bc03a221be01c4cb6a5945a21cc...6b357af7015b60a783a207f7bfc79d732b038294)), adding [10 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...6b357af7015b60a783a207f7bfc79d732b038294) to the base release
- [#3249](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3249) fix(shader): read point samples as texel loads on the Linux/Proton path, with hardening from this fork ([6 commits](https://git.gtahub.st/Lysergia/larpcity/compare/586e5198621d160fad08ba1372eb97bf4ffdde5a...895100611bd5af98034f3ea865e6bd0f4af8f560)), adding [9 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...895100611bd5af98034f3ea865e6bd0f4af8f560) to the base release
- [#2998](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/2998) Bound atmospheric fog tile worklists to the visible grid, with hardening from this fork ([1 commit](https://git.gtahub.st/Lysergia/larpcity/compare/4038c384c1622e623893829af245d3a32d9a61c9...82d0c145f4cc26ee10276a66d3b5470414ef7bbe)), adding [6 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...82d0c145f4cc26ee10276a66d3b5470414ef7bbe) to the base release
- [#1957](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/1957) fix(shaders): bind the cascade tile list as R32_UINT, with hardening from this fork ([3 commits](https://git.gtahub.st/Lysergia/larpcity/compare/391b31a439129fb53abb9ed071b2ef2c6cbe2255...a2bfb426f2e54c1bc9376224cde80ac3f5fbd77a)), adding [5 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...a2bfb426f2e54c1bc9376224cde80ac3f5fbd77a) to the base release
- [#995](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/995) perf(rt): gate rt_counts atomics behind LARP_RT_COUNTS in non-diagnostics builds, with hardening from this fork ([2 commits](https://git.gtahub.st/Lysergia/larpcity/compare/1959a3a622679231d27b212ed45a280713db9520...706ae0f51b4419356aafcf99a49d72654fea6ed4)), adding [8 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...706ae0f51b4419356aafcf99a49d72654fea6ed4) to the base release
- [#844](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/844) shader: LARP_LOOP_EXIT keeps a lane's loops bounded after it meets a limit, with hardening from this fork ([6 commits](https://git.gtahub.st/Lysergia/larpcity/compare/88e555b1d2478a090023d5768d51a0803ce9d591...57cfbefeca9b9a09caa08b7f282546d9dd3c5fde)), adding [10 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...57cfbefeca9b9a09caa08b7f282546d9dd3c5fde) to the base release
- [#3669](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3669) Release title input after F10 closes with the stick held
- [#3534](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3534) fix(input): accept LARP_PROMPTS=pad for the stock Xbox prompts (carries [#1261](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/1261))
- [#3531](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3531) fix(shader): guard idle LDS reads in water culling and the plane shot (carries [#2404](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/2404), [#2410](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/2410)), adding [3 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...d0bbeac7fbb061b5ff58db083b0c1f0dbd001e22) to the base release
- [#3746](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3746) perf(gpu/pager): throttle tight refusal spin-loop with wake-on-free backoff (goal:frame-pacing-perf), adding [3 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...e43641061381ba94df1fa5762b10ba95f2bd4758) to the base release
- [#3640](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3640) fix(gpu/descriptor): find a free dynamic slot run that lies across the search start, adding [2 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...07d7b40c3d751426f08cf2d2cc922c88438a8d7f) to the base release
- [#3756](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3756) perf(fsr): remove temporary allocations from dispatch bookkeeping
- [#3527](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3527) input: let go of mouse buttons whose up message the window never got (supersedes [#1889](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/1889), [#3125](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/3125)), adding [2 commits](https://git.gtahub.st/gamingwithhomie69/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...7bc04c056bff217fbb7f59379b857a320b8659b3) to the base release
- [#4021](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/4021) fix(gpu/rt): on NVIDIA under Wine, keep structures that take updates whole ([#2426](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/2426)), with hardening from this fork ([9 commits](https://git.gtahub.st/Lysergia/larpcity/compare/4ce095a9306a8188b4d14861d19f1d720fba007d...ab7a5026654863010c911d91a581f2ee222ef21c)), adding [22 commits](https://git.gtahub.st/Lysergia/larpcity/compare/3a274a5a62e6fd17974ecbe72b88ec4e3fc1b5d4...ab7a5026654863010c911d91a581f2ee222ef21c) to the base release
- extra change: 2 commits: fix(gpu/rt): on NVIDIA under Wine, finish position copies before builds; refactor(gpu/rt): keeps_whole asks host_facts for the Wine and vendor answers
- extra change: larp-hle: say both ways a host abort ends the process
- extra change: 2 commits: Shaders: no dxil.dll validator on a Linux host in the rayquery test (play); Shaders: six aux sources with [#844](https://git.gtahub.st/gamingwithhomie69/larpcity/issues/844)'s loop_exit_tests.rs (play)

### Help test

Each setting below goes on its own line in `~/.config/larp/linux.env` and takes effect the next time larp starts. Remove the line to go back.

- If texture loading looks wrong, try `LARP_EARLY_UPLOADS=0` in `~/.config/larp/linux.env`: if that fixes it, the cause is [#2253](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/2253).
- If texture sampling looks wrong, try `LARP_SHADER_POINT_LOADS=0` in `~/.config/larp/linux.env`: if that fixes it, the cause is [#3249](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/3249).
- **Experiment (off by default):** `LARP_LOOP_EXIT=1` in `~/.config/larp/linux.env` makes a shader loop that reaches its limit leave through its own exit, as on Windows. Watch for shapes or pixels that look wrong, and any change in smoothness. It comes with [#844](https://git.gtahub.st/gamingwithhomie69/larpcity/pulls/844).

### Source

This build is commit `a29569d008b4f7c2ad80e21455bd258975bc90af`, the tip of the branch [play-20261210T053921Z](https://git.gtahub.st/Lysergia/larpcity/src/branch/play-20261210T053921Z). larp is GPL-3.0; that branch is its source.

It was built locally from that commit.

### SHA-256

| File | SHA-256 |
|---|---|
| `larp-unofficial-v1.3.1-linux-rc.3.20261210T053921Z-UPDATE.zip` | `E3BFE172EB1C0E5D71B789EFFE1456B963BAD05952EBA7327F606E5959BA116C` |
| `Larp/bin/larp.exe` | `7CCE3034A1043560CF6D5B21E253CF1CF433E49ECCCEBB2666F5DCF488E11605` |

### What this is

This is an unofficial build of LarpCity for Linux with Proton. It is LarpCity v1.3.1-linux-rc.3 with the changes listed on the release page (the same list is in `Larp/BUILD.txt`). It is not made or supported by the LarpCity team, so please do not report problems with this build to them.

### Before you start

- You need LarpCity v1.3.1-linux-rc.3 installed and working first. Get it here: https://git.gtahub.st/gamingwithhomie69/larpcity/releases/tag/v1.3.1-linux-rc.3
- Make a backup of your Larp folder, so you can go back if you need to. In the folder that holds it, run: `cp -a Larp Larp-backup`
- Your saves, settings and caches are not in the Larp folder. By default they are in `~/.local/share/larp` and `~/.cache/larp` (or where your `~/.config/larp/linux.env` points). This update does not touch them.

### Steps

1. Download `larp-unofficial-v1.3.1-linux-rc.3.20261210T053921Z-UPDATE.zip` from the release page.
2. Extract it into the folder that holds your Larp folder, not into the Larp folder itself. The zip has a Larp folder inside, so the files land in the right place.
3. When asked, say yes to replacing files.
4. Check that you did not end up with a Larp folder inside your Larp folder (`Larp/Larp`). If you did, delete the inner one and extract again, one folder higher.
5. Start larp the same way as before (see `Larp/README-LINUX.txt`).

Shader cache: the first start after updating rebuilds the shader cache. It is slow, but only once.

### How to check it worked

First, check that the new larp.exe is in place. Open a terminal in the folder that holds your Larp folder (not in the Larp folder itself) and run:

`echo "7cce3034a1043560cf6d5b21e253cf1cf433e49ecccebb2666f5dcf488e11605  Larp/bin/larp.exe" | sha256sum -c`

- `Larp/bin/larp.exe: OK` means the update is in place.
- `Larp/bin/larp.exe: FAILED` means the larp.exe there is not the one from this update, so the files were not replaced. Extract the zip again and say yes to replacing files.
- `No such file or directory` means there is no `Larp/bin/larp.exe` in the folder you ran it from. Go to the folder that holds your Larp folder and run it again.

Second, when larp starts, it writes a log to the terminal and to `play.log` (by default `~/.local/share/larp/play.log`). Near the top, look for this line:

`LarpCity (github.com/larpcity/larp): larp build dev`

If it names a version there instead of `dev`, you are still running the official build: the files were not replaced.

### Going back

Extract the official v1.3.1-linux-rc.3 UPDATE zip (`larp-v1.3.1-linux-rc.3-linux-UPDATE.zip`, from https://git.gtahub.st/gamingwithhomie69/larpcity/releases/tag/v1.3.1-linux-rc.3) the same way, and say yes to replacing files. Or put your backup folder back in place.

### Checking the download

The release page lists the SHA-256 of the zip. To check yours, run this in the folder you downloaded it to:

`sha256sum larp-unofficial-v1.3.1-linux-rc.3.20261210T053921Z-UPDATE.zip`

The code it prints must match the one on the release page (upper or lower case does not matter).
