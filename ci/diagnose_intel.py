"""Run the affected test on an Intel Mac under a heap checker that stops at the bad access."""
import os, subprocess, sys, time

binary, check = sys.argv[1], sys.argv[2]
os.makedirs("diagnosis", exist_ok=True)
subprocess.run(["sysctl", "-n", "machdep.cpu.brand_string", "hw.ncpu", "hw.memsize", "kern.osproductversion"])
subprocess.run(["sudo", "DevToolsSecurity", "-enable"])
single = ["--cache-dir=./.zig-cache", "--test-filter", "issue 13419"]
full = ["--cache-dir=./.zig-cache"]
guard = {"DYLD_INSERT_LIBRARIES": "/usr/lib/libgmalloc.dylib", "MALLOC_FILL_SPACE": "1"}
heap = {"MallocCheckHeapStart": "1000", "MallocCheckHeapEach": "20000", "MallocCheckHeapAbort": "1", "MallocScribble": "1"}


def debug(label, args, env, minutes):
    """Run once under lldb, which stops at the fault before any signal handler does."""
    path = f"diagnosis/{label}.log"
    settings = " ".join(f"{k}={v}" for k, v in env.items())
    command = ["sudo", "lldb", "--batch", "-o", f"settings set target.env-vars {settings}",
               "-o", "process launch", "-k", "thread info", "-k", "register read", "-k", "disassemble --pc",
               "-k", "thread backtrace all", "-k", "quit", "--", binary, *args]
    started = time.time()
    with open(path, "w") as log:
        try:
            code = subprocess.run(command, stdin=subprocess.DEVNULL, stdout=log, stderr=log, timeout=minutes * 60).returncode
        except subprocess.TimeoutExpired:
            code = "timeout"
    text = open(path, errors="replace").read()
    stopped = "stop reason" in text
    print(f"==== {label}: exit {code} after {time.time() - started:.0f}s, stopped at a fault: {stopped}")
    print(text[text.index("stop reason") - 3000 if text.index("stop reason") > 3000 else 0:][:60000] if stopped else text[-4000:], flush=True)
    return stopped


if check == "guard-single":
    for number in range(8):
        if debug(f"guard-single-{number}", [*single, f"--seed={number + 1}"], guard, 40):
            break
elif check == "guard-full":
    debug("guard-full", [*full, "--seed=3"], guard, 160)
else:
    for number in range(4):
        if debug(f"heap-check-{number}", [*full, f"--seed={number + 1}"], heap, 80):
            break
