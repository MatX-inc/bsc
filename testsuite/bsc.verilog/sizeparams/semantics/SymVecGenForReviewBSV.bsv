import Vector::*;
import FIFO::*;

// 1. 482-B4 + 482-H2 + 482-H6 + 482-M1:
//    - Module-level ADef referenced inside AGenPack and AGenReduce (no SimExpand <<loop>>)
//    - User ports/wires named gi_0 and gi_1 (no genvar shadowing)
//    - Depth-12 shared diamond DAG inside AGenPack (linear O(V+E) compile & exact sim)
//    - Guarded generate-if slice (i == 0 ? 0 : raw[i*8-1 : (i-1)*8]) with branch-only defs
interface GenForCoreReviewIfc#(numeric type n, numeric type k);
    method Bit#(TMul#(n, 8)) packWithADef(Bit#(TMul#(n, 8)) raw, Bit#(8) gi_0, Bit#(8) gi_1);
    method Bit#(8)           redWithADef(Bit#(TMul#(n, 8)) raw, Bit#(8) gi_0, Bit#(8) gi_1);
    method Bit#(TMul#(n, 8)) diamondDag(Bit#(TMul#(n, 8)) raw);
    method Bit#(TMul#(n, 8)) guardedShift(Bit#(TMul#(n, 8)) raw);
    method Bit#(TMul#(n, 8)) splitUnproven(Bit#(8) a, Bit#(8) b);
    method Bit#(TMul#(n, 8)) wrapTagUpd(Bit#(TMul#(n, 8)) raw, Bit#(2) key, Bit#(8) newVal);
endinterface

(* synthesize *)
module mkGenForCoreReview(GenForCoreReviewIfc#(n, k));
    Reg#(Bit#(8)) gi_0 <- mkReg(8'h11);
    Reg#(Bit#(8)) gi_1 <- mkReg(8'h22);

    function Bit#(8) diamond12(Bit#(8) x0);
        Bit#(8) x = x0;
        for (Integer d = 0; d < 12; d = d + 1) begin
            x = (x << 1) ^ x ^ 8'h03;
        end
        return x;
    endfunction

    method Bit#(TMul#(n, 8)) packWithADef(Bit#(TMul#(n, 8)) raw, Bit#(8) p_gi_0, Bit#(8) p_gi_1);
        Vector#(n, Bit#(8)) v = unpack(raw);
        // Non-trivial module-level ADef referenced inside AGenPack body
        Bit#(8) bias = (p_gi_0 ^ p_gi_1) + (gi_0 ^ gi_1);
        function Bit#(8) fn(Integer i);
            return v[i] + bias + fromInteger(i);
        endfunction
        return pack(genWith(fn));
    endmethod

    method Bit#(8) redWithADef(Bit#(TMul#(n, 8)) raw, Bit#(8) p_gi_0, Bit#(8) p_gi_1);
        Vector#(n, Bit#(8)) v = unpack(raw);
        Bit#(8) bias = (p_gi_0 + p_gi_1) ^ gi_0;
        function Bit#(8) fn(Integer i);
            return v[i] ^ (bias + fromInteger(i));
        endfunction
        Vector#(n, Bit#(8)) res = genWith(fn);
        return foldl(\+ , 8'h05, res);
    endmethod

    method Bit#(TMul#(n, 8)) diamondDag(Bit#(TMul#(n, 8)) raw);
        Vector#(n, Bit#(8)) v = unpack(raw);
        function Bit#(8) fn(Integer i);
            return diamond12(v[i] + fromInteger(i));
        endfunction
        return pack(genWith(fn));
    endmethod

    method Bit#(TMul#(n, 8)) guardedShift(Bit#(TMul#(n, 8)) raw);
        function Bit#(8) fn(Integer i);
            if (i == 0) return 8'hA5;
            else return raw[i * 8 - 1 : (i - 1) * 8] + fromInteger(i);
        endfunction
        return pack(genWith(fn));
    endmethod

    method Bit#(TMul#(n, 8)) splitUnproven(Bit#(8) a, Bit#(8) b);
        function Bit#(8) fn(Integer i);
            return (i < valueOf(k)) ? a : b;
        endfunction
        return pack(genWith(fn));
    endmethod

    method Bit#(TMul#(n, 8)) wrapTagUpd(Bit#(TMul#(n, 8)) raw, Bit#(2) key, Bit#(8) newVal);
        Vector#(n, Bit#(8)) v = unpack(raw);
        function Bit#(8) fn(Integer i);
            Bit#(8) wideI = fromInteger(i);
            Bit#(2) tag = truncate(wideI);
            return (tag == key) ? newVal : v[i];
        endfunction
        return pack(genWith(fn));
    endmethod
endmodule

// 2. 482-H1 + 482-B1 positive:
//    - User register `regs_0` colliding with `Vector#(n, Reg#(Bit#(8))) regs`
//    - Own-lane joinRules (`regs[i] <= regs[i] + 1`)
interface GenForCollisionIfc#(numeric type n);
    method Action setAll(Bit#(8) v0, Bit#(TMul#(n, 8)) vecVal);
    method Action stepScalar;
    method Bit#(8) getScalar;
    method Bit#(TMul#(n, 8)) getVec;
endinterface

(* synthesize *)
module mkGenForCollision(GenForCollisionIfc#(n));
    Reg#(Bit#(8)) regs_0 <- mkReg(8'hAA);
    Vector#(n, Reg#(Bit#(8))) regs <- replicateM(mkReg(8'h10));
    Reg#(Bit#(2)) phase <- mkReg(0);

    function Rules mkLaneRule(Integer i);
        return (rules
            rule incLane (phase == 1);
                regs[i] <= regs[i] + 8'h01;
            endrule
        endrules);
    endfunction
    Vector#(n, Rules) laneRules = genWith(mkLaneRule);
    addRules(joinRules(laneRules));

    rule finishInc (phase == 1);
        phase <= 2;
    endrule

    method Action setAll(Bit#(8) v0, Bit#(TMul#(n, 8)) vecVal) if (phase == 0);
        regs_0 <= v0;
        writeVReg(regs, unpack(vecVal));
        phase <= 1;
    endmethod

    method Action stepScalar if (phase == 2);
        regs_0 <= regs_0 + 8'h10;
        phase <= 3;
    endmethod

    method Bit#(8) getScalar = regs_0;
    method Bit#(TMul#(n, 8)) getVec = pack(readVReg(regs));
endmodule

// 3. 482-H7:
//    - foldl with init over replicate(f.first) must stay ready when n == 0 and f is empty
//    - w == 0 foldl and pack on Vector#(n, Bit#(0))
interface GenForBoundaryIfc#(numeric type n);
    method Action enq(Bit#(8) x);
    method Bit#(8) foldFifo(Bit#(8) initVal);
    method Bit#(0) foldZeroW(Bit#(0) x);
endinterface

(* synthesize *)
module mkGenForBoundary(GenForBoundaryIfc#(n));
    FIFO#(Bit#(8)) f <- mkFIFO;

    method Action enq(Bit#(8) x);
        f.enq(x);
    endmethod

    method Bit#(8) foldFifo(Bit#(8) initVal);
        Vector#(n, Bit#(8)) v = replicate(f.first);
        return foldl(\+ , initVal, v);
    endmethod

    method Bit#(0) foldZeroW(Bit#(0) x);
        Vector#(n, Bit#(0)) v = replicate(x);
        return foldl(\+ , 0, v);
    endmethod
endmodule

(* synthesize *)
module sysSymVecGenForReviewBSV(Empty);
    GenForCoreReviewIfc#(4, 2) core42 <- mkGenForCoreReview;
    GenForCoreReviewIfc#(2, 5) core25 <- mkGenForCoreReview;
    GenForCoreReviewIfc#(8, 3) core83 <- mkGenForCoreReview;
    GenForCollisionIfc#(3)     coll3  <- mkGenForCollision;
    GenForBoundaryIfc#(0)      bnd0   <- mkGenForBoundary;
    GenForBoundaryIfc#(3)      bnd3   <- mkGenForBoundary;

    Reg#(Bit#(4)) step <- mkReg(0);

    function Bit#(8) refDiamond12(Bit#(8) x0);
        Bit#(8) x = x0;
        for (Integer d = 0; d < 12; d = d + 1)
            x = (x << 1) ^ x ^ 8'h03;
        return x;
    endfunction

    rule r0 (step == 0);
        Bit#(32) raw4 = 32'h04030201;
        Bit#(32) p4   = core42.packWithADef(raw4, 8'h07, 8'h09);
        Bit#(8)  r4   = core42.redWithADef(raw4, 8'h07, 8'h09);
        Bit#(32) d4   = core42.diamondDag(raw4);
        Bit#(32) expD = { refDiamond12(8'h07), refDiamond12(8'h05),
                          refDiamond12(8'h03), refDiamond12(8'h01) };
        Bit#(32) s4   = core42.guardedShift(raw4);
        Bit#(32) sp42 = core42.splitUnproven(8'hAA, 8'h55);
        Bit#(16) sp25 = core25.splitUnproven(8'hAA, 8'h55);
        Bit#(64) raw8 = 64'h0807060504030201;
        Bit#(64) wt8  = core83.wrapTagUpd(raw8, 2'd1, 8'hFF);
        $display("pack=%h red=%h diam_ok=%0d shift=%h sp42=%h sp25=%h wt8=%h",
                 p4, r4, pack(d4 == expD), s4, sp42, sp25, wt8);
        // Check initial state of colliding regs_0 vs regs[0..2]
        $display("coll_init scalar=%h vec=%h", coll3.getScalar, coll3.getVec);
        coll3.setAll(8'hCC, 24'h302010);
        // n == 0 foldFifo must fire while FIFO is empty!
        $display("bnd0=%h zw0=%0d", bnd0.foldFifo(8'h42), bnd0.foldZeroW(0));
        bnd3.enq(8'h0A);
        step <= 1;
    endrule

    rule r1 (step == 1);
        coll3.stepScalar;
        $display("bnd3=%h zw3=%0d", bnd3.foldFifo(8'h05), bnd3.foldZeroW(0));
        step <= 2;
    endrule

    rule r2 (step == 2);
        // regs_0 should be 0xCC + 0x10 = 0xDC; regs[0..2] should be 0x31, 0x21, 0x11
        $display("coll_final scalar=%h vec=%h", coll3.getScalar, coll3.getVec);
        $finish(0);
    endrule
endmodule
