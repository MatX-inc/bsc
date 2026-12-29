"""Check a concrete binding. Use Yosys only on copies of the emitted modules."""
from pathlib import Path
import shutil

FAMILY = Path(__file__).resolve().parent / "family"


def script(subject, binding, storage, args):
    """Build inductive checks for each provider, the open parent and the linked RTL."""
    abstract = subject == "parent"
    child = subject in ("a", "b")
    inline = subject == "inline"
    split = storage == "split" and not abstract
    top = "mk" + subject.upper() if child else ("mkFlat" if inline else "mkTop")
    flags = [f"-DW={args.width}"]
    commands = []
    if abstract:
        commands.extend(["read_verilog -DW=%d SlotLaw.v" % args.width,
                         "copy SlotLaw mkA", "copy SlotLaw mkB",
                         f"chparam -set AGE {binding.a} mkA", f"chparam -set AGE {binding.b} mkB"])
    files = [top + ".v"] if child or abstract or inline else ["mkA.v", "mkB.v", "mkTop.v"]
    commands += ["read_verilog -DBSV_NO_INITIAL_BLOCKS " + " ".join(files),
                 f"hierarchy -check -top {top}", "proc", "flatten", f"select -module {top}"]
    if split:
        flags.append("-DSPLIT")
    if child:
        flags += [f"-DCHILD={top}", f"-DAGE={getattr(binding, subject)}"]
    else:
        flags += [f"-DSEED_A={int(args.seed == 'a')}", f"-DINITIAL={args.width}'d{args.value}",
                  f"-DAGE={getattr(binding, args.seed)}", f"-DLATENCY={binding.latency}"]
    taps = {}
    if inline:
        flags.append("-DINLINE")
        # The native checker abstracts the guard functions. Test their
        # polarity on the RTL even outside the reachable token states.
        commands += ["sat -verify -seq 1 -set primed 1 -prove CAN_FIRE_RL_f_result_prime 0",
                     "sat -verify -seq 1 -set primed 0 -prove CAN_FIRE_RL_f_result_ab 0 "
                     "-prove CAN_FIRE_RL_f_result_ba 0"]
        for rule in ("prime", "ab", "ba"):
            taps["WILL_FIRE_RL_f_result_" + rule] = "tap_" + rule
    for q in ([subject] if child else ["a", "b"]):
        prefix = "" if child else q + "."
        label = "A" if child else q.upper()
        if not child and not inline:
            for port, name in [("EN_enq", "Put"), ("RDY_enq", "CanPut"), ("enq_x", "In"),
                               ("EN_deq", "Take"), ("RDY_deq", "CanTake")]:
                taps[prefix + port] = "tap" + name + label
        prefix = f"f_{q}_" if inline else prefix + ("" if abstract else "slot_")
        if split:
            taps[prefix + "validCell"] = "tapFull" + label
            taps[prefix + "dataCell"] = "tapData" + label
        else:
            taps[prefix + ("contents" if abstract else "packedCell")] = "tapState" + label
        if abstract or getattr(binding, q) > 1:
            taps[prefix + "pending"] = "tapWait" + label
            flags.append("-DDELAY_" + label)
    commands.extend(f"rename {old} {new}" for old, new in taps.items())
    commands += ["expose " + " ".join(taps.values()), "select -clear",
                 "read_verilog " + " ".join(flags) + (" SlotLaw.v" if child else "") + " Check.v",
                 "prep -top Check -flatten", "check -assert"]
    # No initialization assumption. First prove ok after reset. Then prove
    # that any ok clock implies another ok clock, including arbitrary resets.
    sat = "sat -verify -seq 2 -prove-skip 1 -prove ok 1 -show-ports"
    commands += [sat + " -set-at 1 RST_N 0", sat + " -set-at 1 ok 1"]
    return "\n".join(commands) + "\n"


def prove(path, binding, storage, args, run):
    for name in ("Check.v", "SlotLaw.v"):
        shutil.copyfile(FAMILY / name, path / name)
    checked = []
    subjects = ["a", "b", "parent", "linked"]
    if args.native:
        subjects.append("inline")
    for subject in subjects:
        name = "check-" + subject
        (path / (name + ".ys")).write_text(script(subject, binding, storage, args))
        run(path, ["yosys", "-Q", "-s", name + ".ys"], name + ".log")
        checked.append(subject)
    return checked
