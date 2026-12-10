**Fixes a GPU hang on NVIDIA cards under Wine/Proton.** The hang froze the screen and ended in a crash. It was seen during big explosions and some cutscenes. The ray-tracing structure builds now wait for the position copies before them.

If this hang hit you before, the kernel log shows it as `Xid 109 ... CTX SWITCH TIMEOUT` (check with `journalctl -k`). Please report whether this build fixes it for you.
