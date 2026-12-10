// Algebraic reasoning and O(1) fusion over symbolic-length Vector generating
// functions: bounded index parity/affine mux elimination, O(1) pack of
// replicate, masked-write update (including Reg#(Vector#(n, Bit#(w)))
// r[idx] <= val), append, cons, shiftInAt0/N, rotate/rotateR, conditional
// merge, Vector::or/and/any/all/elem, and Eq (structural identity & pack == pack).
import Vector::*;

interface SymVecReasoningIfc#(numeric type n, numeric type w, numeric type idx_w);
   method Action load(Bit#(TMul#(n, w)) raw, Bit#(n) fraw);
   method Action writeDyn(Bit#(idx_w) idx, Bit#(w) val);
   method Action writeStatic0(Bit#(w) val);
   method Action writeStaticLast(Bit#(w) val);
   method Action writeRmw(Bit#(idx_w) idx, Bit#(w) delta);
   method Action writeChained(Bit#(idx_w) i1, Bit#(w) v1, Bit#(idx_w) i2, Bit#(w) v2);
   method Bit#(TMul#(n, w)) getRaw();
   method Bit#(TMul#(n, w)) packRepDyn(Bit#(w) c);
   method Bit#(TMul#(n, w)) packRepConst();
   method Bit#(TMul#(n, w)) packRepZero();
   method Bit#(TMul#(TAdd#(n, n), w)) packAppendSymSym(Bit#(TMul#(n, w)) other);
   method Bit#(TMul#(TAdd#(n, 2), w)) packAppendSymConc(Bit#(w) c0, Bit#(w) c1);
   method Bit#(TMul#(TAdd#(1, n), w)) packCons(Bit#(w) x);
   method Bit#(TMul#(n, w)) packShiftIn0(Bit#(w) x);
   method Bit#(TMul#(n, w)) packShiftInN(Bit#(w) x);
   method Bit#(TMul#(n, w)) packRotate();
   method Bit#(TMul#(n, w)) packRotateR();
   method Bit#(TMul#(n, w)) packCondVec(Bool c, Bit#(w) fill);
   method Bit#(w) muxElimConstDisjoint(Bit#(w) x);
   method Bit#(w) muxElimSameStatic(Bit#(w) x);
   method Bit#(w) muxElimSameDyn(Bit#(idx_w) j, Bit#(w) x);
   method Bit#(w) muxElimParity(Bit#(w) x, Bit#(idx_w) k);
   method Bit#(w) muxElimCrossParity(Bit#(w) x, Bit#(idx_w) rIdx, Bit#(idx_w) cIdx);
   method Bit#(w) muxElimAffineSame(Bit#(w) x, Bit#(idx_w) k);
   method Bool predOr();
   method Bool predAnd();
   method Bool predElemBool(Bool b);
   method Bool predAllEq(Bit#(w) c);
   method Bool predAnyNeq(Bit#(w) c);
   method Bool eqRevRev();
   method Bool eqOther(Bit#(TMul#(n, w)) raw);
   method Bool eqReplicate(Bit#(w) c);
   method Bool eqGenVec();
endinterface

(* synthesize *)
module mkSymVecReasoning(SymVecReasoningIfc#(n, w, idx_w))
   provisos (Add#(2, _n2, n), Add#(1, _n1, n), Add#(1, _w1, w), Add#(1, _i1, idx_w),
             Mul#(n, w, nw), Mul#(n, 1, n),
             Add#(n, n, nn), Mul#(nn, w, nnw),
             Add#(n, 2, np2), Mul#(np2, w, np2w),
             Add#(1, n, np1), Mul#(np1, w, np1w));

   Reg#(Vector#(n, Bit#(w))) r <- mkReg(unpack(0));
   Reg#(Vector#(n, Bool)) flags <- mkReg(unpack(0));

   method Action load(Bit#(nw) raw, Bit#(n) fraw);
      r <= unpack(raw);
      flags <= unpack(fraw);
   endmethod

   method Action writeDyn(Bit#(idx_w) idx, Bit#(w) val);
      r[idx] <= val;
   endmethod

   method Action writeStatic0(Bit#(w) val);
      r[0] <= val;
   endmethod

   method Action writeStaticLast(Bit#(w) val);
      r[valueOf(n) - 1] <= val;
   endmethod

   method Action writeRmw(Bit#(idx_w) idx, Bit#(w) delta);
      r[idx] <= r[idx] + delta;
   endmethod

   method Action writeChained(Bit#(idx_w) i1, Bit#(w) v1, Bit#(idx_w) i2, Bit#(w) v2);
      r <= update(update(r, i1, v1), i2, v2);
   endmethod

   method Bit#(nw) getRaw() = pack(r);

   method Bit#(nw) packRepDyn(Bit#(w) c);
      Vector#(n, Bit#(w)) v = replicate(c);
      return pack(v);
   endmethod
   method Bit#(nw) packRepConst();
      Vector#(n, Bit#(w)) v = replicate(5);
      return pack(v);
   endmethod
   method Bit#(nw) packRepZero();
      Vector#(n, Bit#(w)) v = replicate(0);
      return pack(v);
   endmethod

   method Bit#(nnw) packAppendSymSym(Bit#(nw) other);
      Vector#(n, Bit#(w)) v2 = unpack(other);
      return pack(append(r, v2));
   endmethod

   method Bit#(np2w) packAppendSymConc(Bit#(w) c0, Bit#(w) c1);
      Vector#(2, Bit#(w)) tail2 = cons(c0, cons(c1, nil));
      return pack(append(r, tail2));
   endmethod

   method Bit#(np1w) packCons(Bit#(w) x) = pack(cons(x, r));
   method Bit#(nw) packShiftIn0(Bit#(w) x) = pack(shiftInAt0(r, x));
   method Bit#(nw) packShiftInN(Bit#(w) x) = pack(shiftInAtN(r, x));
   method Bit#(nw) packRotate() = pack(rotate(r));
   method Bit#(nw) packRotateR() = pack(rotateR(r));
   method Bit#(nw) packCondVec(Bool c, Bit#(w) fill) = pack(c ? r : replicate(fill));

   // Bounded index reasoning & mux elimination
   method Bit#(w) muxElimConstDisjoint(Bit#(w) x) = select(update(r, 0, x), 1);
   method Bit#(w) muxElimSameStatic(Bit#(w) x) = select(update(r, valueOf(n) - 1, x), valueOf(n) - 1);
   method Bit#(w) muxElimSameDyn(Bit#(idx_w) j, Bit#(w) x) = select(update(r, j, x), j);

   method Bit#(w) muxElimParity(Bit#(w) x, Bit#(idx_w) k);
      Vector#(nn, Bit#(w)) doubled = append(r, r);
      function Bit#(w) lane(Integer i) = select(update(doubled, 2 * i, x), 2 * i + 1);
      Vector#(n, Bit#(w)) res = genWith(lane);
      return res[k];
   endmethod

   method Bit#(w) muxElimCrossParity(Bit#(w) x, Bit#(idx_w) rIdx, Bit#(idx_w) cIdx);
      Vector#(nn, Bit#(w)) doubled = append(r, r);
      function Vector#(n, Bit#(w)) mkRow(Integer i);
         function Bit#(w) mkCol(Integer j) = select(update(doubled, 2 * i, x), 2 * j + 1);
         return genWith(mkCol);
      endfunction
      Vector#(n, Vector#(n, Bit#(w))) mat = genWith(mkRow);
      return mat[rIdx][cIdx];
   endmethod

   method Bit#(w) muxElimAffineSame(Bit#(w) x, Bit#(idx_w) k);
      Vector#(nn, Bit#(w)) doubled = append(r, r);
      function Bit#(w) lane(Integer i) = select(update(doubled, 2 * i + 1, x), 2 * i + 1);
      Vector#(n, Bit#(w)) res = genWith(lane);
      return res[k];
   endmethod

   // Predicates and Eq
   method Bool predOr() = Vector::\or (flags);
   method Bool predAnd() = Vector::\and (flags);
   method Bool predElemBool(Bool b) = Vector::elem(b, flags);
   method Bool predAllEq(Bit#(w) c);
      function Bool eqC(Bit#(w) x) = (x == c);
      return Vector::all(eqC, r);
   endmethod
   method Bool predAnyNeq(Bit#(w) c);
      function Bool neqC(Bit#(w) x) = (x != c);
      return Vector::any(neqC, r);
   endmethod
   method Bool eqRevRev() = (reverse(reverse(r)) == r);
   method Bool eqOther(Bit#(nw) raw);
      Vector#(n, Bit#(w)) other = unpack(raw);
      return r == other;
   endmethod
   method Bool eqReplicate(Bit#(w) c) = (r == replicate(c));
   method Bool eqGenVec();
      Vector#(n, Integer) gv = genVector;
      return reverse(reverse(gv)) == gv;
   endmethod
endmodule

// Single-element-safe module (only Add#(1, _, n), no Add#(2, _, n) proviso)
// verifying n = 1 edge cases for shiftInAt0/N, rotate/rotateR, replicate,
// cons, in-place r[idx] <= val, predicates, and Eq.
interface SymVecReasonOneIfc#(numeric type n, numeric type w);
   method Action load(Bit#(TMul#(n, w)) raw, Bit#(n) fraw);
   method Action writeIdx(Bit#(4) idx, Bit#(w) val);
   method Bit#(TMul#(n, w)) getRaw();
   method Bit#(TMul#(n, w)) packRep(Bit#(w) c);
   method Bit#(TMul#(TAdd#(1, n), w)) packCons(Bit#(w) x);
   method Bit#(TMul#(n, w)) packSh0(Bit#(w) x);
   method Bit#(TMul#(n, w)) packShN(Bit#(w) x);
   method Bit#(TMul#(n, w)) packRot();
   method Bit#(TMul#(n, w)) packRotR();
   method Bool predOr();
   method Bool predAnd();
   method Bool eqRaw(Bit#(TMul#(n, w)) raw);
endinterface

(* synthesize *)
module mkSymVecReasonOne(SymVecReasonOneIfc#(n, w))
   provisos (Add#(1, _n1, n), Add#(1, _w1, w),
             Mul#(n, w, nw), Mul#(n, 1, n),
             Add#(1, n, np1), Mul#(np1, w, np1w));
   Reg#(Vector#(n, Bit#(w))) r <- mkReg(unpack(0));
   Reg#(Vector#(n, Bool)) flags <- mkReg(unpack(0));

   method Action load(Bit#(nw) raw, Bit#(n) fraw);
      r <= unpack(raw);
      flags <= unpack(fraw);
   endmethod
   method Action writeIdx(Bit#(4) idx, Bit#(w) val);
      r[idx] <= val;
   endmethod
   method Bit#(nw) getRaw() = pack(r);
   method Bit#(nw) packRep(Bit#(w) c);
      Vector#(n, Bit#(w)) v = replicate(c);
      return pack(v);
   endmethod
   method Bit#(np1w) packCons(Bit#(w) x) = pack(cons(x, r));
   method Bit#(nw) packSh0(Bit#(w) x) = pack(shiftInAt0(r, x));
   method Bit#(nw) packShN(Bit#(w) x) = pack(shiftInAtN(r, x));
   method Bit#(nw) packRot() = pack(rotate(r));
   method Bit#(nw) packRotR() = pack(rotateR(r));
   method Bool predOr() = Vector::\or (flags);
   method Bool predAnd() = Vector::\and (flags);
   method Bool eqRaw(Bit#(nw) raw);
      Vector#(n, Bit#(w)) other = unpack(raw);
      return r == other;
   endmethod
endmodule

(* synthesize *)
module sysSymVecReasoningBSV();
   SymVecReasoningIfc#(4, 8, 4) dut <- mkSymVecReasoning;
   SymVecReasoningIfc#(3, 70, 70) wideDut <- mkSymVecReasoning;
   SymVecReasonOneIfc#(1, 8) oneDut <- mkSymVecReasonOne;
   SymVecReasonOneIfc#(4, 8) fourOneDut <- mkSymVecReasonOne;
   Reg#(Bit#(8)) st <- mkReg(0);

   rule step0 (st == 0);
      dut.load(32'h44_33_22_11, 4'b0100);
      wideDut.load({70'h3_0000_0000_0000_0003, 70'h2_0000_0000_0000_0002, 70'h1_0000_0000_0000_0001}, 3'b111);
      oneDut.load(8'h5A, 1'b1);
      fourOneDut.load(32'h44_33_22_11, 4'b0000);
      st <= 1;
   endrule

   rule step1 (st == 1);
      $display("s1a rep=%h %h %h appSS=%h appSC=%h cons=%h",
         dut.packRepDyn(8'hAB), dut.packRepConst(), dut.packRepZero(),
         dut.packAppendSymSym(32'h88_77_66_55),
         dut.packAppendSymConc(8'hC0, 8'hC1),
         dut.packCons(8'hAA));
      $display("s1a sh0=%h shN=%h rot=%h rotR=%h condT=%h",
         dut.packShiftIn0(8'hEE), dut.packShiftInN(8'hFF),
         dut.packRotate(), dut.packRotateR(),
         dut.packCondVec(True, 8'h77));
      $display("s1a mux=%h %h %h par=%h xpar=%h aff=%h",
         dut.muxElimConstDisjoint(8'h99), dut.muxElimSameStatic(8'h99),
         dut.muxElimSameDyn(2, 8'h99), dut.muxElimParity(8'h99, 1),
         dut.muxElimCrossParity(8'h99, 0, 1), dut.muxElimAffineSame(8'h99, 2));
      $display("s1a pred or=%b and=%b elT=%b allEq=%b anyNeq=%b eq=%b %b %b %b",
         dut.predOr(), dut.predAnd(), dut.predElemBool(True),
         dut.predAllEq(8'h11), dut.predAnyNeq(8'h11),
         dut.eqRevRev(), dut.eqOther(32'h44_33_22_11),
         dut.eqReplicate(8'h11), dut.eqGenVec());
      $display("s1a one rep=%h cons=%h sh0=%h shN=%h rot=%h rotR=%h p=%b%b%b",
         oneDut.packRep(8'hCC), oneDut.packCons(8'hDD),
         oneDut.packSh0(8'hEE), oneDut.packShN(8'hFF),
         oneDut.packRot(), oneDut.packRotR(),
         oneDut.predOr(), oneDut.predAnd(), oneDut.eqRaw(8'h5A));
      $display("s1a fourOne sh0=%h shN=%h rot=%h rotR=%h p=%b%b",
         fourOneDut.packSh0(8'hEE), fourOneDut.packShN(8'hFF),
         fourOneDut.packRot(), fourOneDut.packRotR(),
         fourOneDut.predOr(), fourOneDut.predAnd());
      st <= 9;
   endrule

   rule step1b (st == 9);
      $display("s1b condF=%h elF=%b eqOtherF=%b",
         dut.packCondVec(False, 8'h77), dut.predElemBool(False),
         dut.eqOther(32'h44_33_22_12));
      dut.writeDyn(2, 8'h99);
      wideDut.writeDyn(1, 70'h5_1234_5678_9ABC_DEF0);
      oneDut.writeIdx(0, 8'hA5);
      st <= 2;
   endrule

   rule step2 (st == 2);
      $display("s2 afterDyn=%h wideAfterDyn=%h oneAfter=%h",
         dut.getRaw(), wideDut.getRaw(), oneDut.getRaw());
      dut.writeDyn(9, 8'hEE); // OOB no-op
      wideDut.writeDyn(70'h1_0000_0000_0000_0001, 70'h7_FFFF_FFFF_FFFF_FFFF); // wide OOB no-op
      oneDut.writeIdx(1, 8'hBB); // OOB no-op on n=1
      st <= 3;
   endrule

   rule step3 (st == 3);
      $display("s3 afterOob=%h wideAfterOob=%h oneAfterOob=%h",
         dut.getRaw(), wideDut.getRaw(), oneDut.getRaw());
      dut.writeStatic0(8'hF0);
      st <= 4;
   endrule

   rule step4 (st == 4);
      $display("s4 afterSt0=%h", dut.getRaw());
      dut.writeStaticLast(8'hF3);
      st <= 5;
   endrule

   rule step5 (st == 5);
      $display("s5 afterStLast=%h", dut.getRaw());
      dut.writeRmw(1, 8'h05);
      st <= 6;
   endrule

   rule step6 (st == 6);
      $display("s6 afterRmw=%h", dut.getRaw());
      dut.writeChained(0, 8'h55, 3, 8'h55);
      st <= 7;
   endrule

   rule step7 (st == 7);
      $display("s7 afterChained=%h", dut.getRaw());
      dut.load(32'h77_77_77_77, 4'b1111);
      st <= 8;
   endrule

   rule step8 (st == 8);
      $display("s8 uniform or=%b and=%b elF=%b allEq=%b anyNeq=%b eqRep=%b",
         dut.predOr(), dut.predAnd(), dut.predElemBool(False),
         dut.predAllEq(8'h77), dut.predAnyNeq(8'h77), dut.eqReplicate(8'h77));
      $finish(0);
   endrule
endmodule
