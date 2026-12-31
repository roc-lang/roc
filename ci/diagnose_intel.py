"""Loop the affected test on an Intel Mac and print symbolized crash reports."""
import glob, json, os, subprocess, sys, time

binary, filter_minutes, full_minutes = sys.argv[1], float(sys.argv[2]), float(sys.argv[3])
reports = os.path.expanduser("~/Library/Logs/DiagnosticReports")
os.makedirs("diagnosis", exist_ok=True)
seen = set(glob.glob(reports + "/*.ips"))
crashes = 0


def show(path):
    text = open(path).read()
    open("diagnosis/" + os.path.basename(path), "w").write(text)
    body = json.loads(text.split("\n", 1)[1])
    print("==== CRASH REPORT", path, flush=True)
    print(json.dumps(body.get("exception")), json.dumps(body.get("termination")), json.dumps(body.get("asi")))
    images = body["usedImages"]
    for index, thread in enumerate(body["threads"]):
        mark = "  <-- crashed" if thread.get("triggered") else ""
        print(f"-- thread {index}{mark}")
        for frame in thread["frames"][:60]:
            image = images[frame["imageIndex"]]
            name = f"{frame.get('symbol')}+{frame.get('symbolLocation')}"
            if image.get("name") == os.path.basename(binary):
                address = hex(image["base"] + frame["imageOffset"])
                out = subprocess.run(["atos", "-o", binary, "-l", hex(image["base"]), address], capture_output=True, text=True)
                name = out.stdout.strip() or name
            print("   ", image.get("name"), hex(frame["imageOffset"]), name)
        if thread.get("triggered"):
            state = thread.get("threadState", {})
            print("    registers", json.dumps({k: v.get("value") if isinstance(v, dict) else v for k, v in state.items()}))
    sys.stdout.flush()


def collect():
    time.sleep(8)
    for path in sorted(set(glob.glob(reports + "/*.ips")) - seen):
        seen.add(path)
        try:
            show(path)
        except Exception as error:
            print("could not read", path, error, flush=True)


def loop(label, args, workers, minutes, limit, stop_after=None):
    global crashes
    stopped = set()
    end, runs, bad, active = time.time() + minutes * 60, 0, 0, []
    while active or (time.time() < end and bad < limit):
        while len(active) < workers and time.time() < end and bad < limit:
            log = open(f"diagnosis/{label}-{runs}.log", "w+")
            active.append((subprocess.Popen([binary, *args, f"--seed={runs + 1}"], stdout=log, stderr=log), log, runs))
            runs += 1
        time.sleep(1 if stop_after else 0.2)
        for entry in list(active):
            process, log, number = entry
            code = process.poll()
            if code is None and stop_after:
                with open(log.name, errors="replace") as current:
                    if any(stop_after in line and line.rstrip().endswith("OK") for line in current):
                        stopped.add(number)
                        process.kill()
                        process.wait()
                        code = process.returncode
            if code is None:
                continue
            active.remove(entry)
            log.seek(0)
            text = log.read()
            log.close()
            # Roc's own fault handler exits with 134, 136 or 139 instead of dying by the signal.
            if number not in stopped and (code < 0 or code in (134, 136, 139)):
                bad += 1
                crashes += 1
                print(f"==== {label} run {number}: exit {code}\n{text[-9000:]}", flush=True)
                collect()
            else:
                os.remove(log.name)
    print(f"==== {label}: {bad} crashes in {runs} runs", flush=True)


subprocess.run(["sysctl", "-n", "machdep.cpu.brand_string", "hw.ncpu", "hw.memsize", "kern.osproductversion"])
loop("full", ["--cache-dir=./.zig-cache"], 3, full_minutes, 2, "issue 13419: bounded single-use")
if filter_minutes:
    loop("single", ["--cache-dir=./.zig-cache", "--test-filter", "issue 13419"], 3, filter_minutes, 2)
print("total crashes", crashes)
