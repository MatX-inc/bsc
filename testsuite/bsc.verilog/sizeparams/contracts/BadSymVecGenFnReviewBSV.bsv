// Negative contract and diagnostic regressions for PR #480 review findings:
//   - 480.2:  sysBadSignedDiv8    -> G0140 (div(7-1, 2)+1 = 4 overflows UInt#(2))
//   - 480.3:  sysBadMod1N3        -> G0140 (mod(2, 4) = 2 overflows UInt#(1))
//   - 480.5:  sysBadEqBranch8     -> G0140 (i==7 reachable at n=8 overflows UInt#(2))
//   - 480.12 / 480.30: sysBadPackDropDiv -> G0140 (d=0 divides by zero in pack cancellation)
//   - 480.13 / 480.29: mkBadPackLeak     -> compiles via AGenPack without dropping (i == 0) ? a : b
//   - 480.14: mkBadImpCondDep     -> G0143 (index-dependent implicit condition)
//   - 480.15: mkBadPackShort      -> G0141 (Bit#(3) = primArrayPack(primArrayNew(1, 4'hA)))
//   - 480.16: mkBadStaticIdxCheck -> G0143 (isStaticInteger on generator index)
//   - 480.17: mkBadTakeAtHead     -> G0141 (out-of-bounds takeAt even when only head demanded)
//   - 480.31: mkBadUninitUpdRead  -> G0028 (uninitialized symbolic Vector update+read, no G0013)
//   - 480.28: sysBadDropReq       -> G0140 (div(1000-i, 2) overflows Bit#(4))

import Vector::*;
import FIFO::*;

// 480.2
interface SIfc#(numeric type n);
   method UInt#(2) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkBadSignedDivTmpl(SIfc#(n)) provisos (Add#(1, _n, n));
   method UInt#(2) sel(Bit#(4) idx);
      function UInt#(2) lane(Integer i) = fromInteger(div(i - 1, 2) + 1);
      Vector#(n, UInt#(2)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

module sysBadSignedDiv8(Empty);
   SIfc#(8) dut <- mkBadSignedDivTmpl;
   rule r;
      $display("%0d", dut.sel(7));
      $finish(0);
   endrule
endmodule

// 480.3
interface M1Ifc#(numeric type n);
   method UInt#(1) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkBadMod1Tmpl(M1Ifc#(n)) provisos (Add#(1, _n, n));
   method UInt#(1) sel(Bit#(4) idx);
      function UInt#(1) lane(Integer i) = fromInteger(mod(i, 4));
      Vector#(n, UInt#(1)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

module sysBadMod1N3(Empty);
   M1Ifc#(3) dut <- mkBadMod1Tmpl;
   rule r;
      $display("%0d", dut.sel(2));
      $finish(0);
   endrule
endmodule

// 480.5
(* synthesize *)
module mkBadEqBranchTmpl(SIfc#(n));
   method UInt#(2) sel(Bit#(4) idx);
      function UInt#(2) lane(Integer i) = (i == 7) ? fromInteger(i) : 0;
      Vector#(n, UInt#(2)) v = genWith(lane);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 0;
   endmethod
endmodule

module sysBadEqBranch8(Empty);
   SIfc#(8) dut <- mkBadEqBranchTmpl;
   rule r;
      $display("%0d", dut.sel(7));
      $finish(0);
   endrule
endmodule

// 480.12 / 480.30
interface PDIfc#(numeric type n, numeric type d);
   method Bit#(TMul#(n, 4)) sliceOff(Bit#(TMul#(n, 4)) bts, Bit#(TAdd#(d, 1)) _keepD);
endinterface

(* synthesize *)
module mkBadPackDropDivTmpl(PDIfc#(n, d)) provisos (Add#(1, _n, n));
   method Bit#(TMul#(n, 4)) sliceOff(Bit#(TMul#(n, 4)) bts, Bit#(TAdd#(d, 1)) _keepD);
      function Bit#(4) mkE(Integer i);
         Integer off = 0 / valueOf(d);
         return bts[4 * i + off + 3 : 4 * i + off];
      endfunction
      return pack(genWith(mkE));
   endmethod
endmodule

module sysBadPackDropDiv(Empty);
   PDIfc#(2, 0) dut <- mkBadPackDropDivTmpl;
   rule r;
      $display("%02h", dut.sliceOff(8'hAB, 0));
      $finish(0);
   endrule
endmodule

// 480.13 / 480.29
interface PLIfc#(numeric type n);
   method Bit#(TMul#(n, 4)) leak(Bit#(1) sel, Bit#(TMul#(n, 4)) a, Bit#(TMul#(n, 4)) b);
endinterface

module mkBadPackLeak(PLIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(TMul#(n, 4)) leak(Bit#(1) sel, Bit#(TMul#(n, 4)) a, Bit#(TMul#(n, 4)) b);
      function Bit#(4) mkE(Integer i);
         Vector#(2, Bit#(TMul#(n, 4))) choices = cons((i == 0) ? a : b, cons(b, nil));
         Bit#(TMul#(n, 4)) chosen = choices[sel];
         return chosen[4 * i + 3 : 4 * i];
      endfunction
      Vector#(n, Bit#(4)) v = genWith(mkE);
      return pack(v);
   endmethod
endmodule

// 480.14
interface BadImpIfc#(numeric type n);
   method Action enq1(Bit#(8) x);
   method Action enq2(Bit#(8) x);
   method Bool badCond;
endinterface

module mkBadImpCondDep(BadImpIfc#(n)) provisos (Add#(1, _n, n));
   FIFO#(Bit#(8)) f1 <- mkFIFO;
   FIFO#(Bit#(8)) f2 <- mkFIFO;
   method Action enq1(Bit#(8) x) = f1.enq(x);
   method Action enq2(Bit#(8) x) = f2.enq(x);
   method Bool badCond;
      function Bit#(8) f(Integer i) = (i == 0) ? f1.first : f2.first;
      Vector#(n, Bit#(8)) v = genWith(f);
      return impCondOf(v);
   endmethod
endmodule

// 480.15
interface BadPackShortIfc;
   method Bit#(3) get;
endinterface

module mkBadPackShort(BadPackShortIfc);
   method Bit#(3) get;
      return primArrayPack(primArrayNew(1, 4'hA));
   endmethod
endmodule

// 480.16
interface BadStaticChkIfc#(numeric type n);
   method Bit#(8) sel(Bit#(4) idx);
endinterface

module mkBadStaticIdxCheck(BadStaticChkIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) sel(Bit#(4) idx);
      function Bit#(8) tag(Integer i) = isStaticInteger(i) ? 8'd1 : 8'd0;
      Vector#(n, Bit#(8)) v = genWith(tag);
      return v[idx];
   endmethod
endmodule

// 480.17
interface BadTakeAtIfc#(numeric type n);
   method Bit#(8) badHead(Bit#(TMul#(n, 8)) raw);
endinterface

module mkBadTakeAtHead(BadTakeAtIfc#(n)) provisos (Add#(2, _n, n));
   method Bit#(8) badHead(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(2, Bit#(8)) sl = takeAt(valueOf(n) - 1, v);
      return head(sl);
   endmethod
endmodule

// 480.31
interface BadUninitUpdIfc#(numeric type n);
   method Bit#(8) updSel(Bit#(3) idx, Bit#(8) x);
endinterface

module mkBadUninitUpdRead(BadUninitUpdIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) updSel(Bit#(3) idx, Bit#(8) x);
      Vector#(n, Bit#(8)) v;
      v[idx] = x;
      return v[idx];
   endmethod
endmodule

// 480.28
interface DropReqIfc#(numeric type n, numeric type w);
   method Bit#(4) sel(Bit#(2) idx, Bit#(w) _keepW);
endinterface

(* synthesize *)
module mkBadDropReqTmpl(DropReqIfc#(n, w)) provisos (Add#(1, _n, n), Add#(1, _w, w));
   method Bit#(4) sel(Bit#(2) idx, Bit#(w) _keepW);
      function Bit#(4) mkD(Integer i) = fromInteger(div(valueOf(w) - i, 2));
      Vector#(n, Bit#(4)) v = genWith(mkD);
      return v[idx];
   endmethod
endmodule

module sysBadDropReq(Empty);
   DropReqIfc#(2, 1000) dut <- mkBadDropReqTmpl;
   rule r;
      $display("%0d", dut.sel(0, 0));
      $finish(0);
   endrule
endmodule
