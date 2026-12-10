import Vector::*;
import RegFile::*;

// 482-B1: Cross-lane read inside symbolic joinRules violates ORAAT -> G0143.
interface BadCrossLaneRuleIfc#(numeric type n);
    method Bit#(TMul#(n, 8)) rd;
endinterface

module mkBadCrossLaneRule(BadCrossLaneRuleIfc#(n));
    Vector#(n, Reg#(Bit#(8))) regs <- replicateM(mkReg(0));
    function Rules mkLane(Integer i);
        return (rules
            rule swapLane;
                regs[i] <= regs[valueOf(n) - 1 - i];
            endrule
        endrules);
    endfunction
    Vector#(n, Rules) laneRules = genWith(mkLane);
    addRules(joinRules(laneRules));
    method Bit#(TMul#(n, 8)) rd = pack(readVReg(regs));
endmodule

// 482-B2: Unguarded genvar-dependent extract bounds must be projected -> G0140.
interface BadGenExtractOobIfc#(numeric type n);
    method Bit#(TMul#(n, 2)) slice(Bit#(8) x);
endinterface

(* synthesize *)
module mkBadGenExtractOob(BadGenExtractOobIfc#(n));
    method Bit#(TMul#(n, 2)) slice(Bit#(8) x);
        function Bit#(2) fn(Integer i);
            return x[i + 1 : i];
        endfunction
        return pack(genWith(fn));
    endmethod
endmodule

module sysBadGenExtractOob(Empty);
    BadGenExtractOobIfc#(8) dut <- mkBadGenExtractOob;
    rule r;
        $display("%h", dut.slice(8'hAA));
        $finish(0);
    endrule
endmodule

// 482-B3: Nested symbolic replicateM -> G0143.
interface BadNestedReplicateMIfc#(numeric type n);
    method Bit#(8) rd;
endinterface

module mkBadNestedReplicateM(BadNestedReplicateMIfc#(n));
    Vector#(n, Vector#(n, Reg#(Bit#(8)))) mat <- replicateM(replicateM(mkReg(0)));
    method Bit#(8) rd = mat[0][0];
endmodule

// 482-B5: Nested symbolic pack(genWith(... pack(genWith(...)))) -> G0143 (not ICE).
interface BadNestedPackIfc#(numeric type n);
    method Bit#(TMul#(n, TMul#(n, 8))) build(Bit#(8) x);
endinterface

module mkBadNestedPack(BadNestedPackIfc#(n));
    method Bit#(TMul#(n, TMul#(n, 8))) build(Bit#(8) x);
        function Bit#(TMul#(n, 8)) outer(Integer i);
            function Bit#(8) inner(Integer j);
                return x + fromInteger(i) + fromInteger(j);
            endfunction
            return pack(genWith(inner));
        endfunction
        return pack(genWith(outer));
    endmethod
endmodule

// 482-H3: Rule inside symbolic replicateM callback -> G0143.
interface BadReplicateRuleIfc#(numeric type n);
    method Bit#(TMul#(n, 8)) rd;
endinterface

module mkLaneWithRule(Reg#(Bit#(8)));
    Reg#(Bit#(8)) r <- mkReg(0);
    rule bump;
        r <= r + 1;
    endrule
    return r;
endmodule

module mkBadReplicateRule(BadReplicateRuleIfc#(n));
    Vector#(n, Reg#(Bit#(8))) rs <- replicateM(mkLaneWithRule);
    method Bit#(TMul#(n, 8)) rd = pack(readVReg(rs));
endmodule

// 482-H4: Non-empty scheduling pragma inside symbolic joinRules -> G0143.
interface BadGenRulePragmaIfc#(numeric type n);
    method Bit#(TMul#(n, 8)) rd;
endinterface

module mkBadGenRulePragma(BadGenRulePragmaIfc#(n));
    Vector#(n, Reg#(Bit#(8))) regs <- replicateM(mkReg(0));
    function Rules mkLane(Integer i);
        return (rules
            (* descending_urgency = "rA, rB" *)
            rule rA;
                regs[i] <= regs[i] + 1;
            endrule
            rule rB;
                regs[i] <= regs[i] + 2;
            endrule
        endrules);
    endfunction
    Vector#(n, Rules) laneRules = genWith(mkLane);
    addRules(joinRules(laneRules));
    method Bit#(TMul#(n, 8)) rd = pack(readVReg(regs));
endmodule

// 482-H5: Submodule method call with genvar-dependent arg inside AGenPack -> G0143 (not asSignalCheck ICE).
interface BadGenRegFileSubIfc#(numeric type n);
    method Bit#(TMul#(n, 8)) readAll;
endinterface

module mkBadGenRegFileSub(BadGenRegFileSubIfc#(n));
    RegFile#(Bit#(4), Bit#(8)) rf <- mkRegFileFull;
    method Bit#(TMul#(n, 8)) readAll;
        function Bit#(8) fn(Integer i);
            return rf.sub(fromInteger(i));
        endfunction
        return pack(genWith(fn));
    endmethod
endmodule

// 482-H7: Symbolic element width w = 0 instantiated on AGenPack -> G0140 (not wire [-1:0]).
interface BadSymZeroWidthPackIfc#(numeric type n, numeric type w);
    method Bool isZero;
endinterface

(* synthesize *)
module mkBadSymZeroWidthPack(BadSymZeroWidthPackIfc#(n, w));
    method Bool isZero;
        function Bit#(w) fn(Integer i);
            return (i % 2 == 0) ? 0 : ~0;
        endfunction
        Vector#(n, Bit#(w)) v = genWith(fn);
        return (pack(v) == 0);
    endmethod
endmodule

module sysBadSymZeroWidthPack(Empty);
    BadSymZeroWidthPackIfc#(4, 0) dut <- mkBadSymZeroWidthPack;
    rule r;
        $display("%0d", pack(dut.isZero));
        $finish(0);
    endrule
endmodule

// 482-L1: Non-register action ($display) inside symbolic joinActions -> G0143.
interface BadJoinActionsDisplayIfc#(numeric type n);
    method Action showAll;
endinterface

module mkBadJoinActionsDisplay(BadJoinActionsDisplayIfc#(n));
    method Action showAll;
        function Action act(Integer i);
            return $display("lane %0d", i);
        endfunction
        Vector#(n, Action) acts = genWith(act);
        joinActions(acts);
    endmethod
endmodule
