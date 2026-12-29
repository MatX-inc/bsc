#!/usr/bin/env python3
"""Prepare a small, standalone Lean project against schedcheck's actual sources."""
import argparse
from graphlib import TopologicalSorter
from hashlib import sha256
from pathlib import Path
import re
import runpy
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
LIB = HERE / "lib"
THEORY = "util/schedcheck/theory/modular"
GENERATED = "testsuite/bsc.schedcheck/MkPair.lean.expected"
NATIVE = {"Modular", "EmitLemmas", "Scan", "LastCaller", "SiteCond"}
NAME = re.compile(r"[A-Za-z][A-Za-z0-9_]*")
IMPORT = re.compile(r"^import[ \t]+([\w.]+)[ \t]*(?:--.*)?$", re.M)


def collect(args):
    # Read the same schedcheck sources as this checkout. The standalone
    # build records hashes of the actual inputs, including local changes.
    paths = {}
    for folder in (LIB, HERE):
        for path in folder.glob("*.lean"):
            if path.stem in paths or path.stem in NATIVE:
                raise ValueError(f"Ambiguous module {path.stem}")
            paths[path.stem] = path
    for path in (LIB / "Multicycle").glob("*.lean"):
        paths["Multicycle." + path.stem] = path

    roots = ["SchedcheckMulticycle", "Audit"]
    dependencies = []
    data = {}
    reader = (HERE / "surface.py").read_bytes()
    compile_text = runpy.run_path(str(HERE / "surface.py"))["compile_text"]
    documents = {"surface.py": reader}
    examples = [] if args.proof or args.schedule else sorted((HERE / "examples").glob("*.sched"))
    for example in [*examples, *args.schedule]:
        path = "examples/" + example.name
        if path in documents:
            raise ValueError(f"Duplicate schedule filename: {example.name}")
        documents[path] = example.read_bytes()
        name, code = compile_text(documents[path].decode(), str(example))
        if name in data or name in paths:
            raise ValueError(f"Duplicate contract: {name}")
        data[name] = code.encode()
        roots.append(name)
    if args.proof:
        if not args.claim or not all(NAME.fullmatch(n) for n in args.claim.split(".")):
            raise ValueError("Pass --claim with the qualified name of the theorem to audit")
        for example in ("GeneratedPair", "InferPair", "PairFootprints", "PairAtomic", "PairNative", "PairExample",
                        "PairTiming", "PairInferred", "PairInitiation", "TimingChecks", "InitiationChecks",
                        "TimedCallsTest", "Overlap", "RowFootprintExamples",
                        "AccRows", "PipeRows", "PipeFootprints", "PipePrefix",
                        "RowAccumulator", "RowPipeline", "RowAdmission", "RowSystem", "SharedSchedule",
                        "SharedArbiter", "SharedScale", "ExchangeRows", "MethodExamples"):
            paths.pop(example, None)
        for path in [*args.generated, args.proof]:
            if path.suffix != ".lean" or not NAME.fullmatch(path.stem):
                raise ValueError(f"Expected a single Lean module name for {path}")
            name = path.stem
            if name in paths or name in data or name in NATIVE or name in {"Init", "Std", "Lean", "Review"}:
                raise ValueError(f"Module name already in use: {name}")
            paths[name] = path
            roots.append(name)
        claims = [args.claim]
    else:
        if args.claim or args.generated:
            raise ValueError("Pass --proof with --generated or --claim")
        claims = ["Schedcheck.Multicycle." + n for n in
                  ("checked_schedule", "checked_target", "checkOrder_exact", "PhaseSchedule.drained_exact",
                   "before_endPhase",
                   "rows_publish_atomically", "rows_publish_atomically_enclosing",
                   "rows_publish_atomically_physical", "rows_final_state", "checked_rows_publish_atomically",
                   "checkOrder_publishes_atomically", "rows_source_atomicity",
                   "opaque_rows_publish_atomically",
                   "rows_cover_iff_supported", "canonical_rows_sound_and_complete",
                   "product_rows_cover_footprints", "enclose_rows_cover_footprints",
                   "enclose_two_children_rows_cover", "checked_row_result", "common_order_atomicity",
                   "inferOrder_iff", "inferOrder_unchanged")]
        claims.extend("Multicycle.Annotations.RowOrder." + n for n in
                      ("infer_sound", "infer_iff", "keep_priority", "can_precede_iff", "forced_iff",
                       "common_sound", "common_iff"))
        claims.extend("Multicycle.ValueFlow.Composition.SerialRecipe." + n for n in
                      ("check_iff", "infer_sound", "infer_iff"))
        claims.extend("Multicycle.Annotations.RowGate." + n for n in ("infer_sound", "infer_iff"))
        claims.extend("Multicycle.Annotations.MethodRows." + n for n in
                      ("selected_lift", "forbids_lift", "synthesize_eq", "canonical_at",
                       "canonical_forbids", "covers", "principal_iff", "exact_iff", "agrees"))
        claims.extend("Multicycle.Annotations.Horizon." + n for n in
                      ("Access.conflicts_iff", "Pattern.bounded_depth", "Pattern.horizon",
                       "Pattern.inventory_exact", "Pattern.check_exact", "Pattern.generate_exact",
                       "Pattern.generate_cover", "probes_complete", "Pattern.extend_exact",
                       "Pattern.fromInventory_eq", "Line.read_iff", "inspect_bin", "endpoints_fit",
                       "Pattern.check_unbounded", "Pattern.generate_test", "Offset.separation_iff",
                       "Pattern.minII_le", "Pattern.minII_pos", "Pattern.minII_iff", "Pattern.minII_bound",
                       "Pattern.mem_blockers", "Pattern.blockers_empty", "Pattern.critical_pair",
                       "Pattern.minII_stream", "Pattern.check_minII_iff",
                       "Pattern.minIIWith_iff", "Pattern.minIIWith_none"))
        claims.extend("Multicycle.ClockSearch." + n for n in
                      ("Window.mem", "assignments_iff", "forced_iff", "Edge.least"))
        claims.extend("Multicycle.Annotations.TimingInference.Placement." + n for n in
                      ("ordered_iff", "bounds_iff", "atLeast_iff", "accepts_iff", "solutions_iff",
                       "all_masks", "matched", "minimum", "meet_fits", "delay_mask", "delay_fits",
                       "self_mask", "possible_of_fits", "earliest_iff", "unconstrained", "impossible_iff"))
        claims.extend("Schedcheck.Multicycle.TimingProgram." + n for n in
                      ("actual_eq", "native_iff", "alternatives_iff", "infer_iff", "representative",
                       "placement_iff", "feasible_iff", "forcedPlacement_iff", "forcedPublication_iff",
                       "delay", "unpinned", "selected", "coverage", "test_rows", "reservations_iff",
                       "minII_eq", "check_minII_iff", "intervals_complete", "fastest_spec", "fastest_none",
                       "legalGrid_iff", "checkStream_iff", "fastestStream_spec", "fastestStream_none"))
        claims.extend("Multicycle.ValueFlow.Composition.Reservation." + n for n in
                      ("decision", "refused_iff", "sublist", "maximal",
                       "outstanding", "bounded", "safe", "faithful_iff",
                       "selected_iff_collision", "rows_exact", "passes_iff", "checked",
                       "modulo_iff", "checkPeriod_iff", "layouts_iff", "can_schedule_iff",
                       "Sustains.nodup", "minimumPeriod_none", "minimumPeriod_iff"))
        dependencies.extend([("rows_publish_atomically", "Multicycle.ProtectedCut.constraints_establish_atomicity"),
                             ("rows_final_state", "Multicycle.ProtectedCut.reorder"),
                             ("checked_row_result", "rows_publish_atomically"),
                             ("common_order_atomicity", "rows_publish_atomically")])
        dependencies.extend([
            ("TimingProgram.placement_iff", "Multicycle.ClockSearch.Edge.least"),
            ("TimingProgram.forcedPublication_iff", "Multicycle.Annotations.TimingInference.Placement.atLeast_iff"),
            ("TimingProgram.selected", "Multicycle.Annotations.TimingInference.Placement.earliest_iff"),
            ("TimingProgram.selected", "PhaseSchedule.drained_exact"),
            ("TimingProgram.coverage", "Multicycle.Annotations.Horizon.Pattern.generate_cover"),
            ("TimingProgram.test_rows", "Multicycle.Annotations.Horizon.Pattern.horizon"),
            ("TimingProgram.check_minII_iff", "Multicycle.Annotations.Horizon.Pattern.generate_test"),
            ("TimingProgram.check_minII_iff", "Multicycle.Annotations.Horizon.Pattern.minII_iff"),
            ("TimingProgram.fastest_spec", "TimingProgram.representative"),
            ("TimingProgram.fastest_spec", "Multicycle.Annotations.Horizon.Pattern.minII_stream"),
            ("TimingProgram.fastest_spec", "Multicycle.ValueFlow.Composition.Reservation.checkPeriod_iff"),
            ("TimingProgram.fastest_none", "TimingProgram.intervals_complete"),
            ("TimingProgram.legalGrid_iff", "PhaseSchedule.drained_exact"),
            ("TimingProgram.checkStream_iff", "TimingProgram.legalGrid_iff"),
            ("TimingProgram.fastestStream_spec", "TimingProgram.fastest_spec"),
            ("TimingProgram.fastestStream_spec", "TimingProgram.legalGrid_iff"),
            ("TimingProgram.fastestStream_none", "TimingProgram.fastest_none"),
        ])
        if examples:
            import emitted
            data["MkPair"] = (ROOT / GENERATED).read_bytes()
            data["MkPairMethods"] = emitted.adapter("MkPair", data["MkPair"].decode()).encode()
            for source in (HERE / "emitted.py", emitted.TEMPLATE):
                documents[source.name] = source.read_bytes()
            roots.extend(["GeneratedPair", "PairInferred", "TimingChecks", "TimedCallsTest", "Overlap",
                          "SurfaceChecks", "RowSystem", "SharedScale", "InitiationChecks",
                          "ExchangeRows", "MethodExamples"])
            for namespace, names in (
                ("Exchange", ("legal_iff", "domain_iff", "solutions_iff", "impossible_iff",
                              "coherent", "build", "erase", "grants_iff", "start", "selected")),
                ("MethodBody", ("workload_iff", "twoOffers_workload")),
                ("MethodBody.Contract", ("one_method", "describes", "coverage", "selected",
                                         "publishes", "grants_iff", "service_iff", "stable", "responses",
                                         "refute_pair", "canServe_iff",
                                         "failure_iff", "refused", "accepts_iff", "promises_iff",
                                         "verify", "entry", "ready_iff", "implement",
                                         "horizon_exact", "infer", "verified_iff", "no_implementation", "short_iff",
                                         "servesPin_iff", "rigid_iff", "rigid")),
                ("MethodBody.Register", ("Valid.locality", "run_iff")),
                ("MkPairMethods", ("keys_eq", "covers", "program", "valid", "emitted",
                                   "clean", "idle", "certified")),
                ("MethodExamples", ("checked", "mixed", "refuse_early", "fixed_cases",
                                    "fixed_result", "missed_pin")),
            ):
                claims.extend(f"Schedcheck.Multicycle.{namespace}.{name}" for name in names)
            dependencies.extend(("MethodBody.Contract.canServe_iff", name) for name in
                                ("Multicycle.Annotations.Horizon.Pattern.check_minII_iff",
                                 "Multicycle.Annotations.RowGate.infer_sound"))
            dependencies.extend(("MethodExamples.fixed_result", name) for name in
                                ("MethodBody.Contract.rigid", "MethodBody.Contract.rigid_iff",
                                 "Multicycle.ValueFlow.Composition.Refinement.check_iff",
                                 "rows_publish_atomically"))
            dependencies.extend(("Exchange.selected", name) for name in
                                ("Exchange.solutions_iff", "Exchange.build", "Exchange.erase",
                                 "Exchange.grants_iff", "MethodBody.Contract.verify",
                                 "Multicycle.Annotations.RowGate.infer_sound",
                                 "rows_publish_atomically", "rows_final_state"))
            dependencies.extend(("MethodExamples.checked", name) for name in
                                ("MkPair.built", "MkPair.fpOk", "MkPairMethods.program",
                                 "MkPairMethods.emitted", "MkPairMethods.valid",
                                 "MethodBody.Register.Valid.locality", "MethodBody.Register.run_iff",
                                 "MethodBody.Contract.ready_iff", "MethodBody.Contract.stable",
                                 "MethodBody.Contract.infer", "MethodBody.Contract.horizon_exact",
                                 "Multicycle.Annotations.RowGate.infer_iff",
                                 "MethodBody.Contract.service_iff", "MethodBody.Contract.one_method",
                                 "Multicycle.Annotations.Horizon.Pattern.generate_cover",
                                 "Multicycle.Annotations.Horizon.Pattern.check_minII_iff",
                                 "Multicycle.Annotations.RowGate.infer_sound",
                                 "rows_publish_atomically", "rows_final_state"))
            claims.extend("Schedcheck.Multicycle.TimingChecks." + n for n in
                          ("cross_method", "strict", "phases", "table_forces", "inverted", "chain",
                           "diagnostic_limit", "unsupported_rows"))
            claims.extend("Schedcheck.Multicycle.InitiationChecks." + n for n in
                          ("boundaries", "accumulator", "pair", "limiting_sites", "shared_wire", "periods",
                           "nonadjacent", "combined", "selection", "choice", "circuit"))
            claims.extend("Schedcheck.Multicycle.PairTiming." + n for n in
                          ("clocks_injective", "target_eq", "self_forward", "cross_forward", "determined",
                           "write_clock", "resize", "complete", "forward_choices", "sparse_choices",
                           "forced", "exact_choices", "pinned",
                           "priority", "collision", "recovered", "standard", "faster", "from_rows",
                           "held", "unanchored", "all_delays", "neither_forced", "regenerated",
                           "exact_rows", "aligned_all", "forward_passes", "bridge", "by_spacing",
                           "inferred_circuit", "faster_circuit", "unanchored_circuit", "rows_circuit",
                           "held_circuit", "same_circuit", "same_wires", "interval", "Repetition.rows_iff",
                           "Repetition.issued", "Repetition.native", "Repetition.bridge", "Repetition.inferred",
                           "Repetition.optimized"))
            claims.extend("Schedcheck.Multicycle." + n for n in
                          ("GeneratedPair.footprints", "GeneratedPair.calls_in_footprint",
                           "GeneratedPair.compiled", "GeneratedPair.emitted_eq",
                           "InferPair.matches_fp", "InferPair.rule_idle", "InferPair.covers",
                           "InferPair.sample", "InferPair.two_placements", "InferPair.program_accesses",
                           "InferPair.inferred_local", "InferPair.method_iff",
                           "InferPair.rule_unchanged", "InferPair.clean_eq",
                           "PairFootprints.placement", "PairFootprints.scheduled",
                           "PairFootprints.depth_eq", "PairFootprints.checked",
                           "PairFootprints.timed", "PairFootprints.issued", "PairFootprints.locality",
                           "PairFootprints.exact_rows", "PairFootprints.cover", "PairFootprints.step_iff",
                           "PairFootprints.executes_iff", "PairFootprints.progress", "PairFootprints.publishes",
                           "PairFootprints.built", "PairFootprints.group_executes", "PairFootprints.tick",
                           "PairFootprints.prefix_executes", "PairFootprints.hardware",
                           "PairFootprints.hardware_drained",
                           "PairFootprints.Circuit.drives", "PairFootprints.Circuit.step",
                           "PairFootprints.Circuit.assertions", "PairFootprints.Circuit.ready",
                           "PairFootprints.Example.launches", "PairFootprints.Example.boundaries",
                           "PairFootprints.Example.check_pair",
                           "PairFootprints.Example.forward_iff", "PairFootprints.Example.crossed",
                           "PairFootprints.Example.accepted",
                           "PairFootprints.Example.outcomes", "PairFootprints.Example.different",
                           "PairFootprints.Example.same", "PairFootprints.Example.aligned_three",
                           "PairFootprints.Example.hardware_three", "PairFootprints.Example.wire_values",
                           "PairFootprints.Example.verified_circuit", "PairFootprints.Example.verified_drain",
                           "PairFootprints.Example.no_serial_drain",
                           "Overlap.overlap", "Overlap.backpressure",
                           "SurfaceChecks.emitted_pairs", "SurfaceChecks.tight",
                           "SurfaceChecks.order_choices", "SurfaceChecks.hidden_direction",
                           "SurfaceChecks.guarded_orders", "SurfaceChecks.gate_choices",
                           "SurfaceChecks.permanent_exclusion", "SurfaceChecks.zero_horizon",
                           "SurfaceChecks.publication_horizon",
                           "RowFootprintExamples.reg_rows_cover_footprints",
                           "RowFootprintExamples.reg_any_placement_publishes_atomically",
                           "RowFootprintExamples.reg_missing_separate_breaks_atomicity",
                           "RowFootprintExamples.AccHorizon.depth_eq",
                           "RowFootprintExamples.AccHorizon.describes",
                           "RowFootprintExamples.AccHorizon.checked",
                           "RowFootprintExamples.AccHorizon.exported",
                           "RowFootprintExamples.acc_rows_cover_footprints",
                           "RowFootprintExamples.acc_any_placement_publishes_atomically",
                           "RowFootprintExamples.opaque_supplier_publishes_atomically",
                           "RowFootprintExamples.enclosing_delayed_publishes_atomically",
                           "RowFootprintExamples.enclosing_visibility_violation_breaks_atomicity",
                           "AccRows.physical_iff", "AccRows.supports_iff", "AccRows.uniform",
                           "AccRows.reuse_iff", "AccRows.method_iff", "AccRows.canonical_iff",
                           "AccRows.project_eq", "AccRows.project_iff", "AccRows.fromCalls_exact",
                           "AccRows.projected_examples", "AccRows.table_eq", "AccRows.table_exact",
                           "AccRows.contract_iff", "AccRows.native_iff", "AccRows.native_trace_iff",
                           "AccRows.mixed_at_five",
                           "PipeRows.exported", "PipeRows.children_iff", "PipeRows.visible",
                           "PipeRows.Scaler.interfere_iff", "PipeRows.Scaler.cover", "PipeRows.cover",
                           "PipeRows.run_total", "PipeRows.block_eq", "PipeRows.step_value",
                           "PipeRows.clear_value", "PipeRows.publishes", "PipeRows.enclose",
                           "PipeRows.checked_prefix", "PipeRows.recorded",
                           "RowAccumulator.mac_interval", "RowAccumulator.checked", "RowAccumulator.atomic",
                           "RowAccumulator.writeback_value",
                           "RowPipeline.scale_rows", "RowPipeline.offsets", "RowPipeline.alternatives",
                           "RowPipeline.scheduled",
                           "RowPipeline.synthesized_iff", "RowPipeline.step",
                           "RowPipeline.child_order_iff", "RowPipeline.allows_clear_iff",
                           "RowPipeline.with_clear_iff", "RowPipeline.clear_at_five", "RowPipeline.delayed_clear",
                           "RowAdmission.inferred", "RowAdmission.legal_iff", "RowAdmission.depth_minimal",
                           "RowAdmission.grants", "RowSystem.route_correct", "RowSystem.traffic",
                           "RowSystem.retirement", "RowSystem.mixed", "RowSystem.pipe",
                           "RowSystem.result_at", "RowSystem.retry",
                           "Shared.intervals", "Shared.options_iff", "Shared.alternatives", "Shared.public_prefix",
                           "Shared.public_iff", "Shared.service", "Shared.indivisible",
                           "Shared.work_conserving", "Shared.requested", "Shared.choice_iff",
                           "Shared.occupancy", "Shared.grants_eq",
                           "Shared.traffic", "Shared.unchanged", "Shared.step_issued", "Shared.direct_issued",
                           "Shared.direct_service", "Shared.reserved", "Shared.two_slots",
                           "Shared.needs_history", "Shared.fixed_turn", "Shared.fixed_contention",
                           "Shared.policy_iff", "Shared.policies_iff",
                           "Shared.route", "Shared.scale_slot", "Shared.step_pins", "Shared.direct_pins",
                           "Shared.outputs", "Shared.grants_visible", "Shared.fair_pins_iff",
                           "Shared.implements", "Shared.retry"))
            dependencies.extend(("PairTiming." + theorem, "PairTiming.bridge") for theorem in
                                ("inferred_circuit", "faster_circuit", "unanchored_circuit",
                                 "rows_circuit", "held_circuit"))
            dependencies.extend([
                ("RowAccumulator.atomic", "RowAccumulator.mac_interval"),
                ("RowAccumulator.checked", "RowFootprintExamples.AccHorizon.exported"),
                ("RowAccumulator.checked", "Multicycle.Annotations.Horizon.Pattern.check_minII_iff"),
                ("PairTiming.Repetition.inferred", "TimingProgram.selected"),
                ("PairTiming.Repetition.bridge", "PairTiming.interval"),
                ("PairTiming.Repetition.bridge", "TimingProgram.check_minII_iff"),
                ("InitiationChecks.circuit", "InitiationChecks.selection"),
                ("InitiationChecks.circuit", "TimingProgram.fastestStream_spec"),
                ("InitiationChecks.circuit", "PairTiming.Repetition.native"),
                ("InitiationChecks.circuit", "PairTiming.Repetition.issued"),
                ("InitiationChecks.circuit", "Multicycle.ValueFlow.Composition.Reservation.checkPeriod_iff"),
                ("InitiationChecks.circuit", "InferPair.program_accesses"),
                ("InitiationChecks.circuit", "MkPair.built"),
                ("InitiationChecks.circuit", "PairFootprints.hardware_drained"),
                ("InitiationChecks.circuit", "rows_publish_atomically_physical"),
                ("InitiationChecks.circuit", "rows_final_state"),
                ("PairFootprints.placement", "TimingProgram.actual_eq"),
                ("PairFootprints.cover", "TimingProgram.coverage"),
                ("PairTiming.complete", "PairTiming.write_clock"),
                ("PairTiming.complete", "PairTiming.resize"),
                ("PairTiming.complete", "TimingProgram.actual_eq"),
                ("PairTiming.complete", "TimingProgram.alternatives_iff"),
                ("PairTiming.exact_rows", "Multicycle.Annotations.Horizon.Pattern.check_unbounded"),
                ("PairTiming.exact_rows", "InferPair.program_accesses"),
                ("PairTiming.all_delays", "TimingProgram.delay"),
                ("PairTiming.same_wires", "PairTiming.regenerated"),
                ("PairTiming.same_wires", "PairTiming.same_circuit"),
                ("PairTiming.inferred_circuit", "PairTiming.standard"),
                ("PairTiming.faster_circuit", "PairTiming.faster"),
                ("PairTiming.unanchored_circuit", "PairTiming.unanchored"),
                ("PairTiming.rows_circuit", "PairTiming.from_rows"),
                ("PairTiming.held_circuit", "PairTiming.held"),
                ("PairTiming.inferred_circuit", "TimingProgram.selected"),
                ("PairTiming.inferred_circuit", "Multicycle.ClockSearch.Edge.least"),
                ("PairTiming.inferred_circuit", "PhaseSchedule.drained_exact"),
                ("PairTiming.inferred_circuit", "TimingProgram.test_rows"),
                ("PairTiming.inferred_circuit", "TimingProgram.coverage"),
                ("PairTiming.inferred_circuit", "PairTiming.aligned_all"),
                ("PairTiming.inferred_circuit", "MkPair.built"),
                ("PairTiming.inferred_circuit", "PhaseSchedule.built_serial"),
                ("PairTiming.inferred_circuit", "PairFootprints.Circuit.step"),
                ("PairTiming.inferred_circuit", "InferPair.program_accesses"),
                ("PairTiming.inferred_circuit", "PairFootprints.publishes"),
                ("PairTiming.inferred_circuit", "rows_publish_atomically_physical"),
                ("PairTiming.inferred_circuit", "rows_final_state"),
                ("GeneratedPair.calls_in_footprint", "MkPair.fpOk"),
                ("GeneratedPair.calls_in_footprint", "GeneratedPair.footprints"),
                ("PairFootprints.issued", "MkPair.fpOk"),
                ("PairFootprints.issued", "InferPair.matches_fp"),
                ("PairFootprints.issued", "InferPair.program_accesses"),
                ("PairFootprints.publishes", "PairFootprints.placement"),
                ("PairFootprints.publishes", "InferPair.program_accesses"),
                ("PairFootprints.publishes", "InferPair.inferred_local"),
                ("PairFootprints.publishes", "InferPair.method_iff"),
                ("PairFootprints.publishes", "Multicycle.Annotations.Horizon.Pattern.horizon"),
                ("PairFootprints.publishes", "rows_publish_atomically_physical"),
                ("PairFootprints.publishes", "rows_final_state"),
                ("PairFootprints.Example.crossed", "PairFootprints.exact_rows"),
                ("PairFootprints.Example.different", "PairFootprints.executes_iff"),
                ("PairFootprints.Example.same", "PairFootprints.publishes"),
                ("PairFootprints.Example.verified_circuit", "MkPair.built"),
                ("PairFootprints.Example.verified_circuit", "PhaseSchedule.built_serial"),
                ("PairFootprints.Example.verified_circuit", "InferPair.rule_unchanged"),
                ("PairFootprints.Example.verified_circuit", "PairFootprints.Circuit.step"),
                ("PairFootprints.Example.verified_circuit", "PairFootprints.Example.aligned_three"),
                ("PairFootprints.Example.verified_circuit", "PairFootprints.Example.forward_iff"),
                ("PairFootprints.Example.verified_circuit", "PairFootprints.publishes"),
                ("PairFootprints.Example.verified_circuit", "rows_publish_atomically_physical"),
                ("PairFootprints.Example.verified_drain", "PairFootprints.prefix_executes"),
                ("PairFootprints.Example.verified_drain", "rows_final_state"),
                ("PairFootprints.Example.verified_drain", "MkPair.built"),
                ("PairFootprints.Example.no_serial_drain", "PairFootprints.Example.wire_values"),
                ("PairFootprints.Example.no_serial_drain", "PairFootprints.executes_iff"),
                ("RowFootprintExamples.acc_rows_cover_footprints", "RowFootprintExamples.AccHorizon.exported"),
                ("RowFootprintExamples.acc_rows_cover_footprints", "Multicycle.Annotations.Horizon.Pattern.generate_cover"),
                ("RowAccumulator.atomic", "Multicycle.Annotations.Horizon.Pattern.horizon"),
                ("RowSystem.pipe", "RowFootprintExamples.AccHorizon.exported"),
                ("AccRows.canonical_iff", "Multicycle.Annotations.Horizon.Pattern.horizon"),
                ("AccRows.table_exact", "Multicycle.Annotations.Horizon.Pattern.fromInventory_eq"),
                ("AccRows.table_exact", "Multicycle.Annotations.Horizon.probes_complete"),
                ("AccRows.table_exact", "Multicycle.Annotations.MethodRows.canonical_at"),
                ("AccRows.table_exact", "AccRows.project_eq"),
                ("AccRows.reuse_iff", "Multicycle.Annotations.MethodRows.forbids_lift"),
                ("AccRows.canonical_iff", "Multicycle.Annotations.MethodRows.agrees"),
                ("AccRows.canonical_iff", "AccRows.reuse_iff"),
                ("AccRows.fromCalls_exact", "Multicycle.Annotations.MethodRows.synthesize_eq"),
                ("AccRows.fromCalls_exact", "AccRows.canonical_iff"),
                ("AccRows.native_trace_iff", "AccRows.contract_iff"),
                ("PipeRows.cover", "enclose_two_children_rows_cover"),
                ("PipeRows.cover", "RowFootprintExamples.acc_rows_cover_footprints"),
                ("PipeRows.cover", "PipeRows.Scaler.cover"),
                ("PipeRows.cover", "PipeRows.visible"),
                ("PipeRows.publishes", "PipeRows.cover"),
                ("PipeRows.publishes", "rows_publish_atomically_physical"),
                ("PipeRows.enclose", "PipeRows.children_iff"),
                ("PipeRows.enclose", "AccRows.native_iff"),
                ("PipeRows.enclose", "PipeRows.publishes"),
                ("RowAccumulator.atomic", "RowFootprintExamples.acc_rows_cover_footprints"),
                ("RowAccumulator.atomic", "checked_row_result"),
                ("RowAccumulator.writeback_value", "RowAccumulator.atomic"),
                ("RowPipeline.scheduled", "checked_schedule"),
                ("RowPipeline.scheduled", "RowAccumulator.atomic"),
                ("RowPipeline.synthesized_iff", "checked_target"),
                ("RowPipeline.synthesized_iff", "RowAccumulator.atomic"),
                ("RowPipeline.step", "rows_publish_atomically"),
                ("RowAdmission.grants", "RowAdmission.legal_iff"),
                ("RowAdmission.legal_iff", "Multicycle.Annotations.RowGate.infer_sound"),
                ("RowSystem.mixed", "RowAdmission.grants"),
                ("RowSystem.mixed", "RowPipeline.scheduled"),
                ("RowSystem.mixed", "RowSystem.retirement"),
                ("RowSystem.mixed", "rows_publish_atomically"),
                ("RowSystem.pipe", "RowSystem.mixed"),
                ("RowSystem.pipe", "RowSystem.traffic"),
                ("RowSystem.pipe", "RowPipeline.scale_rows"),
                ("RowSystem.pipe", "rows_publish_atomically"),
                ("RowSystem.pipe", "PipeRows.checked_prefix"),
                ("RowSystem.pipe", "AccRows.canonical_iff"),
                ("RowSystem.pipe", "enclose_two_children_rows_cover"),
                ("RowSystem.result_at", "RowSystem.pipe"),
                ("RowSystem.result_at", "PipeRows.publishes"),
                ("RowSystem.result_at", "PipeRows.step_value"),
                ("RowSystem.result_at", "PipeRows.clear_value"),
                ("RowSystem.retry", "RowSystem.pipe"),
                ("Shared.options_iff", "Multicycle.ValueFlow.Composition.Reservation.layouts_iff"),
                ("Shared.service", "Shared.public_prefix"),
                ("Shared.service", "Multicycle.ValueFlow.Composition.Reservation.rows_exact"),
                ("Shared.service", "Multicycle.ValueFlow.Composition.Reservation.checkPeriod_iff"),
                ("Shared.traffic", "Multicycle.ValueFlow.Composition.Reservation.checked"),
                ("Shared.traffic", "Shared.public_prefix"),
                ("Shared.traffic", "Shared.occupancy"),
                ("Shared.outputs", "Shared.scale_slot"),
                ("Shared.outputs", "rows_publish_atomically"),
                ("Shared.policies_iff", "Shared.fair_pins_iff"),
                ("Shared.policies_iff", "Shared.implements"),
                ("Shared.policies_iff", "rows_publish_atomically"),
                ("Shared.implements", "Shared.traffic"),
                ("Shared.implements", "Shared.outputs"),
                ("Shared.implements", "Shared.grants_visible"),
                ("Shared.implements", "Shared.two_slots"),
                ("Shared.implements", "Shared.fixed_contention"),
                ("Shared.implements", "RowPipeline.scale_rows"),
                ("Shared.implements", "rows_publish_atomically"),
                ("Shared.retry", "Shared.implements"),
            ])

    review = [f"import {name}" for name in roots]
    review.extend(["#audit_multicycle", "#audit_schedcheck_extension"])
    if args.proof:
        review.append(f"#audit_client {args.claim} in {args.proof.stem}")
    else:
        review.extend(f"#audit_claim {name}" for name in claims)
        for claim, target in dependencies:
            if not target.startswith(("Multicycle.", "MkPair.")):
                target = "Schedcheck.Multicycle." + target
            review.append(f"#audit_uses Schedcheck.Multicycle.{claim} => {target}")
    data["Review"] = ("\n".join(review) + "\n").encode()
    graph = {}

    def add(name):
        if name in graph:
            return
        if name in NATIVE:
            data[name] = (ROOT / THEORY / f"{name}.lean").read_bytes()
        elif name in paths:
            data[name] = paths[name].read_bytes()
        elif name not in data:
            raise ValueError(f"Missing import {name}. Supply all emitted modules with --generated")
        source = data[name].decode()
        deps = sorted({dep for dep in IMPORT.findall(source)
                       if dep.split(".")[0] not in {"Init", "Std", "Lean"}})
        graph[name] = deps
        for dep in deps:
            add(dep)

    add("Review")
    list(TopologicalSorter(graph).static_order())
    if args.proof:
        def reaches(name, seen):
            if name not in seen:
                seen.add(name)
                for dep in graph[name]:
                    reaches(dep, seen)

        used = set()
        reaches(args.proof.stem, used)
        required = {"SchedcheckMulticycle", *(p.stem for p in args.generated),
                    *(n for n in roots if n.startswith("Contract_"))}
        if not required <= used:
            raise ValueError(f"Proof must import these modules directly or indirectly: {sorted(required - used)}")
    if reader != (HERE / "surface.py").read_bytes():
        raise ValueError("Reader changed during preparation")
    return data, graph, documents


def write_project(out, data, graph, documents):
    modules = " ".join(sorted(data))
    make = [".DEFAULT_GOAL := check", ".DELETE_ON_ERROR:", ".PHONY: check build replay",
            "export LEAN_PATH := $(CURDIR)/build", "export LEAN_NUM_THREADS := 2",
            "build: build/Review.olean",
            "replay: build", f"\tleanchecker --verbose {modules}",
            "check: replay", "\tsha256sum --quiet -c SURFACE.sha256",
            f"\t@echo 'PASS: {len(data)} modules against schedcheck'", ""]
    manifest = []
    def target(n):
        return "build/" + n.replace(".", "/") + ".olean"

    for name, buf in sorted(data.items()):
        rel = name.replace(".", "/") + ".lean"
        path = out / rel
        path.parent.mkdir(exist_ok=True, parents=True)
        path.write_bytes(buf)
        manifest.append(f"{sha256(buf).hexdigest()}  {rel}")
        deps = " ".join(map(target, graph[name]))
        flags = "" if name in NATIVE else " -DwarningAsError=true"
        make += [f"{target(name)}: {rel} {deps}".rstrip(),
                 "\t@mkdir -p $(@D)", f"\tlean -j2{flags} -o $@ $<", ""]
    (out / "Makefile").write_text("\n".join(make))
    (out / "lean-toolchain").write_bytes((HERE / "lean-toolchain").read_bytes())
    (out / "SOURCES.sha256").write_text("\n".join(manifest) + "\n")
    manifest = []
    for rel, raw in sorted(documents.items()):
        path = out / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(raw)
        manifest.append(f"{sha256(raw).hexdigest()}  {rel}")
    (out / "SURFACE.sha256").write_text("\n".join(manifest) + "\n")
    for source in (HERE / "Annotations.md", HERE / "ModuleSchedule.hs"):
        (out / source.name).write_bytes(source.read_bytes())
    # Keep the guide's examples available even in a custom client build.
    # Only the modules imported by Review.lean count as checked inputs.
    for source in (HERE / "examples").glob("*.sched"):
        destination = out / "guide-examples" / source.name
        destination.parent.mkdir(exist_ok=True)
        destination.write_bytes(source.read_bytes())
    for name in ("Language.md", "Scheduling.md"):
        guide = (HERE / name).read_text()
        (out / name).write_text(guide.replace("examples/", "guide-examples/"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True, help="new directory for a standalone build")
    parser.add_argument("--generated", type=Path, action="append", default=[],
                        help="schedcheck-emitted Lean module, repeat for dependencies")
    parser.add_argument("--proof", type=Path, help="client Lean file importing SchedcheckMulticycle")
    parser.add_argument("--claim", help="qualified theorem in the proof to audit")
    parser.add_argument("--schedule", type=Path, action="append", default=[],
                        help="public .sched contract with optional examples, repeatable")
    args = parser.parse_args()
    if args.out.exists() or args.out.is_symlink():
        parser.error("--out must be a new path")
    try:
        data, graph, documents = collect(args)
        with tempfile.TemporaryDirectory(dir=args.out.parent) as tmp:
            staged = Path(tmp) / "project"
            staged.mkdir()
            write_project(staged, data, graph, documents)
            staged.rename(args.out)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    print(f"Prepared {len(graph)} modules in {args.out}. Run make -C {args.out} -j4 check")


if __name__ == "__main__":
    main()
