// Comprehensive co-simulation regressions for PR #480 review findings:
//   - 480.2:  signed div projection over bounded index (n=7 pass)
//   - 480.3:  correlated quadratic i*i-i (n=4) and exact mod(i,4) :: UInt#(1) (n=2)
//   - 480.4:  nested generator with dependent hardware index select through concrete parent
//   - 480.5:  equality branch refinement i==7 ? fromInteger(i) : 0 at n=0 and n=2
//   - 480.6:  shared cell across refined branch arms: choose(i, i < 2)
//   - 480.7:  nested independent method indices inside refined branch arm
//   - 480.8 / 480.27: wide/signed dynamic lowering (narrow div, abs, signed div/mod/quot/rem, min/max)
//   - 480.9:  64-bit comparison overflow (`i * 2^64 == 0` and `i * 2^64 + i == 0`)
//   - 480.10: dynamic ceiling-log2 (`log2(i + 1)`) for both literal and hardware index
//   - 480.11: unsigned Bit#(1) negative-origin index update/select and Bit#(3) extract index
//   - 480.14: impCondOf(primArrayNew(n, fifo.first)) preserves FIFO notEmpty guard
//   - 480.15: Array::packArray with symbolic result width vsz=9, 16, 20 on 2x8-bit cells
//   - 480.17: Vector::takeAt valid symbolic slice
//   - 480.18: non-negative clamping on Array::takeAt(primArrayNew(4, True), n-3, 0) at n=1, 4
//   - 480.19: Array::concat on empty symbolic outer array at n=0 and n=3
//   - 480.20: Array::packArray of empty Array#(Bit#(w)) into Bit#(0) at w=0 (demanded via isStaticValue)
//   - 480.21: zero-row transpose length parity (symbolic n=3 vs concrete n=3)
//   - 480.23: 10 static writes in a loop + miss on symbolic Vector
//   - 480.24: d=12 chained conditional map (`v = g[k] ? map(inc, v) : v`) stays linear
//   - 480.25: adversarial size parameter literally named `__dyn_idx_0`
//   - 480.33: static rotate/rotateR/shiftInAtN at n=1 and append at n1=0 / n2=0
//   - 480.34: 1D stencil with two-sided PrimBAnd guard at n=1, 2, 4
//   - 480.35: explicit Bit#(4) ICSize index guarded by `idx < n` at a >= n

import Vector::*;
import Array::*;
import FIFO::*;

// 480.2: signed div(i - 1, 2) + 1 :: UInt#(2) fits up to n = 7
interface SignedDivIfc#(numeric type n);
   method UInt#(2) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkSignedDivProj(SignedDivIfc#(n)) provisos (Add#(1, _n, n));
   method UInt#(2) sel(Bit#(4) idx);
      function UInt#(2) lane(Integer i) = fromInteger(div(i - 1, 2) + 1);
      Vector#(n, UInt#(2)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

// 480.3: quadratic i*i - i :: UInt#(8) and mod(i, 4) :: UInt#(1)
interface QuadModIfc#(numeric type n);
   method UInt#(8) selQuad(Bit#(4) idx);
endinterface

(* synthesize *)
module mkQuadFit(QuadModIfc#(n)) provisos (Add#(1, _n, n));
   method UInt#(8) selQuad(Bit#(4) idx);
      function UInt#(8) lane(Integer i) = fromInteger(i * i - i);
      Vector#(n, UInt#(8)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

interface Mod1Ifc#(numeric type n);
   method UInt#(1) selMod(Bit#(4) idx);
endinterface

(* synthesize *)
module mkMod1Fit(Mod1Ifc#(n)) provisos (Add#(1, _n, n));
   method UInt#(1) selMod(Bit#(4) idx);
      function UInt#(1) lane(Integer i) = fromInteger(mod(i, 4));
      Vector#(n, UInt#(1)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

// 480.4: nested dependent hardware index select through concrete parent
interface NestedDepIfc#(numeric type n);
   method Bit#(8) selNested(Bit#(3) iIdx, Bit#(4) jIdx);
endinterface

(* synthesize *)
module mkNestedDep(NestedDepIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) selNested(Bit#(3) iIdx, Bit#(4) jIdx);
      function Bit#(8) outerLane(Integer i);
         function Bit#(8) innerLane(Integer j);
            return (j == i * i) ? fromInteger(j) : 8'hFF;
         endfunction
         Vector#(n, Bit#(8)) inner = genWith(innerLane);
         return inner[jIdx];
      endfunction
      Vector#(n, Bit#(8)) outer = genWith(outerLane);
      return outer[iIdx];
   endmethod
endmodule

// 480.5: equality branch refinement i == 7 ? fromInteger(i) : 0 (valid for n <= 7, incl n = 0, 2)
interface EqBranchIfc#(numeric type n);
   method UInt#(2) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkEqBranch(EqBranchIfc#(n));
   method UInt#(2) sel(Bit#(4) idx);
      function UInt#(2) lane(Integer i) = (i == 7) ? fromInteger(i) : 0;
      Vector#(n, UInt#(2)) v = genWith(lane);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 0;
   endmethod
endmodule

// 480.6: shared cell across refined branches: choose(i, i < 2)
interface SharedCellIfc#(numeric type n);
   method Bool sel(Bit#(4) idx);
   method Bool selLet(Bit#(4) idx);
endinterface

function Bool chooseBool(Integer i, Bool b);
   return (i == 0) ? b : !b;
endfunction

(* synthesize *)
module mkSharedCell(SharedCellIfc#(n)) provisos (Add#(1, _n, n));
   method Bool sel(Bit#(4) idx);
      function Bool f(Integer i) = chooseBool(i, i < 2);
      Vector#(n, Bool) v = genWith(f);
      return v[idx];
   endmethod
   method Bool selLet(Bit#(4) idx);
      function Bool f(Integer i);
         Bool b = (i < 2);
         return (i == 0) ? b : !b;
      endfunction
      Vector#(n, Bool) v = genWith(f);
      return v[idx];
   endmethod
endmodule

// 480.7: nested independent method index inside refined branch arm
interface NestedIdxIfc#(numeric type n);
   method Bit#(8) sel(Bit#(4) i1, Bit#(4) i2);
endinterface

(* synthesize *)
module mkNestedIdx(NestedIdxIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) sel(Bit#(4) i1, Bit#(4) i2);
      Vector#(n, Bit#(8)) inner = genWith(fromInteger);
      function Bit#(8) lane(Integer i) = (i == 0) ? inner[i2] : 8'd1;
      Vector#(n, Bit#(8)) outer = genWith(lane);
      return outer[i1];
   endmethod
endmodule

// 480.8 / 480.27 / 480.9 / 480.10: wide signed arithmetic, 2^64 cmp, dynamic log2
interface DynArithIfc#(numeric type n);
   method Bit#(4) selNarrowDiv(Bit#(4) idx);
   method Bit#(2) selHalfDiv(Bit#(4) idx);
   method Int#(8) selAbs(Bit#(4) idx);
   method Int#(8) selDivSign(Bit#(4) idx);
   method Bit#(8) selDivSign3(Bit#(4) idx);
   method Int#(8) selModSign(Bit#(4) idx);
   method Int#(8) selRemSign(Bit#(4) idx);
   method Int#(8) selMinSign(Bit#(4) idx);
   method Bool    selBigCmp1(Bit#(4) idx);
   method Bool    selBigCmp2(Bit#(4) idx);
   method Bit#(8) selLogLit;
   method Bit#(8) selLogDyn(Bit#(4) idx);
endinterface

(* synthesize *)
module mkDynArith(DynArithIfc#(n)) provisos (Add#(3, _n, n));
   method Bit#(4) selNarrowDiv(Bit#(4) idx);
      function Bit#(4) f(Integer i) = fromInteger((i + 10) / 3);
      Vector#(n, Bit#(4)) v = genWith(f);
      return v[idx];
   endmethod
   method Bit#(2) selHalfDiv(Bit#(4) idx);
      function Bit#(2) f(Integer i) = fromInteger(i / 2);
      Vector#(n, Bit#(2)) v = genWith(f);
      return v[idx];
   endmethod
   method Int#(8) selAbs(Bit#(4) idx);
      function Int#(8) f(Integer i) = fromInteger(abs(i - 3));
      Vector#(n, Int#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Int#(8) selDivSign(Bit#(4) idx);
      function Int#(8) f(Integer i) = fromInteger(div(i - 5, 2));
      Vector#(n, Int#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Bit#(8) selDivSign3(Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(div(i - 3, 2));
      Vector#(n, Bit#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Int#(8) selModSign(Bit#(4) idx);
      function Int#(8) f(Integer i) = fromInteger(mod(i - 5, 2));
      Vector#(n, Int#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Int#(8) selRemSign(Bit#(4) idx);
      function Int#(8) f(Integer i) = fromInteger(rem(i - 5, 2));
      Vector#(n, Int#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Int#(8) selMinSign(Bit#(4) idx);
      function Int#(8) f(Integer i) = fromInteger(min(i - 3, 1 - i));
      Vector#(n, Int#(8)) v = genWith(f);
      return v[idx];
   endmethod
   method Bool selBigCmp1(Bit#(4) idx);
      function Bool f(Integer i) = (i * 18446744073709551616 == 0);
      Vector#(n, Bool) v = genWith(f);
      return v[idx];
   endmethod
   method Bool selBigCmp2(Bit#(4) idx);
      function Bool f(Integer i) = (i * 18446744073709551616 + i == 0);
      Vector#(n, Bool) v = genWith(f);
      return v[idx];
   endmethod
   method Bit#(8) selLogLit;
      function Bit#(8) f(Integer i) = fromInteger(log2(i + 1));
      Vector#(n, Bit#(8)) v = genWith(f);
      return v[2];
   endmethod
   method Bit#(8) selLogDyn(Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(log2(i + 1));
      Vector#(n, Bit#(8)) v = genWith(f);
      return v[idx];
   endmethod
endmodule

// 480.11 & 480.35: negative-origin Bit#(1) index update/select, Bit#(3) extract index,
// and guarded ICSize dynamic select with a >= n
interface BitIdxEncIfc#(numeric type n, numeric type a);
   method Bit#(8) updAndRead1;
   method Bit#(8) updAndRead0;
   method Bit#(8) updAndReadIx;
   method Bit#(1) extractWrap(Bit#(8) src, Bit#(4) idx);
   method Bit#(8) guardedSel;
endinterface

(* synthesize *)
module mkBitIdxEnc(BitIdxEncIfc#(n, a)) provisos (Add#(2, _n, n));
   method Bit#(8) updAndRead1;
      Vector#(n, Bit#(8)) v = replicate(0);
      Bit#(1) ix = fromInteger(valueOf(n) - 4);
      v[ix] = 8'h5A;
      return v[1];
   endmethod
   method Bit#(8) updAndRead0;
      Vector#(n, Bit#(8)) v = replicate(0);
      Bit#(1) ix = fromInteger(valueOf(n) - 4);
      v[ix] = 8'h5A;
      return v[0];
   endmethod
   method Bit#(8) updAndReadIx;
      Vector#(n, Bit#(8)) v = replicate(0);
      Bit#(1) ix = fromInteger(valueOf(n) - 4);
      v[ix] = 8'h5A;
      return v[ix];
   endmethod
   method Bit#(1) extractWrap(Bit#(8) src, Bit#(4) idx);
      function Bit#(1) lane(Integer i);
         Bit#(3) k = fromInteger(i - 1);
         return src[k:k];
      endfunction
      Vector#(n, Bit#(1)) v = genWith(lane);
      return v[idx];
   endmethod
   method Bit#(8) guardedSel;
      function Bit#(8) f(Integer i) = fromInteger(i + 16);
      Vector#(n, Bit#(8)) v = genWith(f);
      Bit#(4) idx = fromInteger(valueOf(a));
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 8'hFF;
   endmethod
endmodule

// 480.14: impCondOf on replicated guarded FIFO expression
interface ImpCondSymIfc#(numeric type n);
   method Action enq(Bit#(8) x);
   method Action deq;
   method Bool arrCond;
endinterface

(* synthesize *)
module mkImpCondSym(ImpCondSymIfc#(n)) provisos (Add#(1, _n, n));
   FIFO#(Bit#(8)) f <- mkFIFO;
   method Action enq(Bit#(8) x) = f.enq(x);
   method Action deq = f.deq;
   method Bool arrCond;
      Array#(Bit#(8)) xs = primArrayNew(valueOf(n), f.first);
      return impCondOf(xs);
   endmethod
endmodule

// 480.15: Array::packArray with symbolic result width vsz on 2 x 8-bit cells
interface PackArrayVszIfc#(numeric type vsz);
   method Bit#(vsz) getPacked;
endinterface

(* synthesize *)
module mkPackArrayVsz(PackArrayVszIfc#(vsz)) provisos (Add#(8, _v, vsz));
   method Bit#(vsz) getPacked;
      Array#(Bit#(8)) arr = primArrayNew(2, 8'hA5);
      return packArray(arr);
   endmethod
endmodule

// 480.17 / 480.18 / 480.19 / 480.20 / 480.21: takeAt, arrayLength clamp, concat empty,
// packArray Bit#(0) at w=0, zero-row transpose length parity
interface LibEdgeIfc#(numeric type n, numeric type s, numeric type w);
   method Bit#(8) takeAtValid(Bit#(4) idx);
   method Bit#(8) clampedLen;
   method Bit#(8) concatLen;
   method Bool    emptyPack0Static;
   method Bit#(8) zeroRowTransLen;
endinterface

(* synthesize *)
module mkLibEdges(LibEdgeIfc#(n, s, w)) provisos (Add#(2, _k, n));
   method Bit#(8) takeAtValid(Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(i + 10);
      Vector#(n, Bit#(8)) v = genWith(f);
      Vector#(2, Bit#(8)) sl = takeAt(valueOf(s), v);
      return sl[idx];
   endmethod
   method Bit#(8) clampedLen;
      return fromInteger(arrayLength(Array::takeAt(primArrayNew(4, True), valueOf(n) - 3, 0)));
   endmethod
   method Bit#(8) concatLen;
      return fromInteger(arrayLength(Array::concat(primArrayNew(valueOf(n), primArrayNew(2, True)))));
   endmethod
   method Bool emptyPack0Static;
      Array#(Bit#(w)) emptyArr = primArrayNewU(0);
      Bit#(0) p = packArray(emptyArr);
      return isStaticValue(p);
   endmethod
   method Bit#(8) zeroRowTransLen;
      Vector#(0, Vector#(n, Bool)) rows = nil;
      return fromInteger(arrayLength(vectorToArray(transpose(rows))));
   endmethod
endmodule

// Separate n>=0 module for testing n=0 concatLen and n=1 clampedLen
interface LibZeroEdgeIfc#(numeric type n);
   method Bit#(8) clampedLen;
   method Bit#(8) concatLen;
endinterface

(* synthesize *)
module mkLibZeroEdges(LibZeroEdgeIfc#(n));
   method Bit#(8) clampedLen;
      return fromInteger(arrayLength(Array::takeAt(primArrayNew(4, True), valueOf(n) - 3, 0)));
   endmethod
   method Bit#(8) concatLen;
      return fromInteger(arrayLength(Array::concat(primArrayNew(valueOf(n), primArrayNew(2, True)))));
   endmethod
endmodule

// 480.23: 10 static writes in a loop + miss on symbolic Vector
interface TenWritesIfc#(numeric type n);
   method Bit#(8) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkTenWrites(TenWritesIfc#(n)) provisos (Add#(11, _n, n));
   method Bit#(8) sel(Bit#(4) idx);
      Vector#(n, Bit#(8)) v = replicate(8'hEE);
      for (Integer j = 0; j < 10; j = j + 1)
         v[j] = fromInteger(j + 1);
      return v[idx];
   endmethod
endmodule

// 480.24: d=12 chained conditional map (`v = g[k] ? map(inc, v) : v`) stays linear
interface ChainMap12Ifc#(numeric type n);
   method Bit#(8) sel(Bit#(12) g, Bit#(4) idx);
endinterface

(* synthesize *)
module mkChainMap12(ChainMap12Ifc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) sel(Bit#(12) g, Bit#(4) idx);
      function Bit#(8) inc(Bit#(8) x) = x + 1;
      Vector#(n, Bit#(8)) v = genWith(fromInteger);
      for (Integer k = 0; k < 12; k = k + 1)
         v = (g[k] == 1) ? map(inc, v) : v;
      return v[idx];
   endmethod
endmodule

// 480.25: adversarial module parameter literally named `__dyn_idx_0`
interface AdvParamIfc#(numeric type __dyn_idx_0);
   method Bit#(8) sel(Bit#(4) idx);
endinterface

(* synthesize *)
module mkAdvParam(AdvParamIfc#(__dyn_idx_0)) provisos (Add#(1, _m, __dyn_idx_0));
   method Bit#(8) sel(Bit#(4) idx);
      function Bit#(8) lane(Integer i) = fromInteger(valueOf(__dyn_idx_0) * 16 + i);
      Vector#(__dyn_idx_0, Bit#(8)) v = genWith(lane);
      return v[idx];
   endmethod
endmodule

// 480.33: static rotate/rotateR/shiftInAtN at n=1 and append at n1=0 / n2=0
interface BoundaryCombIfc#(numeric type n1, numeric type n2);
   method Bit#(8) rot0(Bit#(TMul#(n1, 8)) raw);
   method Bit#(8) rotR0(Bit#(TMul#(n1, 8)) raw);
   method Bit#(8) shiftN0(Bit#(TMul#(n1, 8)) raw, Bit#(8) x);
   method Bit#(8) app0(Bit#(TMul#(n1, 8)) r1, Bit#(8) fill2);
endinterface

(* synthesize *)
module mkBoundaryComb(BoundaryCombIfc#(n1, n2))
   provisos (Add#(1, _n1, n1), Add#(n1, n2, ntot), Add#(1, _nt, ntot));
   method Bit#(8) rot0(Bit#(TMul#(n1, 8)) raw);
      Vector#(n1, Bit#(8)) v = unpack(raw);
      return rotate(v)[0];
   endmethod
   method Bit#(8) rotR0(Bit#(TMul#(n1, 8)) raw);
      Vector#(n1, Bit#(8)) v = unpack(raw);
      return rotateR(v)[0];
   endmethod
   method Bit#(8) shiftN0(Bit#(TMul#(n1, 8)) raw, Bit#(8) x);
      Vector#(n1, Bit#(8)) v = unpack(raw);
      return shiftInAtN(v, x)[0];
   endmethod
   method Bit#(8) app0(Bit#(TMul#(n1, 8)) r1, Bit#(8) fill2);
      Vector#(n1, Bit#(8)) v1 = unpack(r1);
      Vector#(n2, Bit#(8)) v2 = replicate(fill2);
      return append(v1, v2)[0];
   endmethod
endmodule

// 480.34: 1D stencil with two-sided PrimBAnd guard
interface StencilIfc#(numeric type n);
   method Bit#(8) at(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
endinterface

(* synthesize *)
module mkStencil(StencilIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(8) at(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      function Bit#(8) step(Integer i) =
         (i >= 1 && i < valueOf(n) - 1) ? (v[i - 1] + v[i + 1]) : 0;
      Vector#(n, Bit#(8)) out = genWith(step);
      return out[idx];
   endmethod
endmodule

(* synthesize *)
module sysSymVecGenFnReviewBSV(Empty);
   SignedDivIfc#(7)     dutDiv7    <- mkSignedDivProj;
   QuadModIfc#(4)       dutQuad4   <- mkQuadFit;
   Mod1Ifc#(2)          dutMod2    <- mkMod1Fit;
   NestedDepIfc#(4)     dutNestDep <- mkNestedDep;
   EqBranchIfc#(0)      dutEq0     <- mkEqBranch;
   EqBranchIfc#(2)      dutEq2     <- mkEqBranch;
   SharedCellIfc#(3)    dutShare   <- mkSharedCell;
   NestedIdxIfc#(4)     dutNestIdx <- mkNestedIdx;
   DynArithIfc#(8)      dutArith   <- mkDynArith;
   BitIdxEncIfc#(3, 5)  dutEncOob  <- mkBitIdxEnc;
   BitIdxEncIfc#(3, 2)  dutEncIn   <- mkBitIdxEnc;
   ImpCondSymIfc#(3)    dutImp     <- mkImpCondSym;
   PackArrayVszIfc#(9)  dutPack9   <- mkPackArrayVsz;
   PackArrayVszIfc#(16) dutPack16  <- mkPackArrayVsz;
   PackArrayVszIfc#(20) dutPack20  <- mkPackArrayVsz;
   LibEdgeIfc#(5, 2, 0) dutLib     <- mkLibEdges;
   LibZeroEdgeIfc#(0)   dutZero0   <- mkLibZeroEdges;
   LibZeroEdgeIfc#(1)   dutZero1   <- mkLibZeroEdges;
   LibZeroEdgeIfc#(4)   dutZero4   <- mkLibZeroEdges;
   TenWritesIfc#(12)    dutTen     <- mkTenWrites;
   ChainMap12Ifc#(4)    dutChain12 <- mkChainMap12;
   AdvParamIfc#(5)      dutAdv     <- mkAdvParam;
   BoundaryCombIfc#(1, 0) dutBnd10 <- mkBoundaryComb;
   StencilIfc#(1)       dutSten1   <- mkStencil;
   StencilIfc#(2)       dutSten2   <- mkStencil;
   StencilIfc#(4)       dutSten4   <- mkStencil;

   Reg#(Bit#(4)) st <- mkReg(0);

   rule r0 (st == 0);
      $display("s0: div=%0d quad=%0d mod=%0d nestDep=%0d eq0=%0d eq2=%0d share=%0d,%0d nestIdx=%0d",
               dutDiv7.sel(0), dutQuad4.selQuad(0), dutMod2.selMod(0),
               dutNestDep.selNested(0, 0), dutEq0.sel(0), dutEq2.sel(0),
               pack(dutShare.sel(0)), pack(dutShare.selLet(0)), dutNestIdx.sel(0, 2));
      $display("a0: narrow=%0d half=%0d abs=%0d divS=%0d divS3=%02h modS=%0d remS=%0d minS=%0d big=%0d,%0d log=%0d,%0d",
               dutArith.selNarrowDiv(6), dutArith.selHalfDiv(4),
               dutArith.selAbs(1), dutArith.selDivSign(2), dutArith.selDivSign3(0),
               dutArith.selModSign(2), dutArith.selRemSign(2), dutArith.selMinSign(1),
               pack(dutArith.selBigCmp1(0)), pack(dutArith.selBigCmp2(0)),
               dutArith.selLogLit, dutArith.selLogDyn(0));
      $display("e0: u1=%02h u0=%02h uix=%02h ext=%0d gOob=%02h gIn=%02h impE=%0d",
               dutEncOob.updAndRead1, dutEncOob.updAndRead0, dutEncOob.updAndReadIx,
               dutEncOob.extractWrap(8'h80, 0), dutEncOob.guardedSel, dutEncIn.guardedSel,
               pack(dutImp.arrCond));
      dutImp.enq(8'h42);
      st <= 1;
   endrule

   rule r1 (st == 1);
      $display("s1: div=%0d quad=%0d mod=%0d nestDep=%0d eq2=%0d share=%0d,%0d nestIdx=%0d",
               dutDiv7.sel(1), dutQuad4.selQuad(1), dutMod2.selMod(1),
               dutNestDep.selNested(1, 1), dutEq2.sel(1),
               pack(dutShare.sel(1)), pack(dutShare.selLet(1)), dutNestIdx.sel(1, 2));
      $display("a1: big=%0d,%0d log=%0d ext=%0d impF=%0d",
               pack(dutArith.selBigCmp1(1)), pack(dutArith.selBigCmp2(1)),
               dutArith.selLogDyn(1), dutEncOob.extractWrap(8'h80, 1),
               pack(dutImp.arrCond));
      dutImp.deq;
      $display("p1: p9=%03h p16=%04h p20=%05h",
               dutPack9.getPacked, dutPack16.getPacked, dutPack20.getPacked);
      Vector#(0, Vector#(3, Bool)) concRows = nil;
      Bit#(8) concTransLen = fromInteger(arrayLength(vectorToArray(transpose(concRows))));
      $display("l1: takeAt=%0d clamp=%0d,%0d,%0d concat=%0d,%0d pack0=%0d trans=%0d,%0d",
               dutLib.takeAtValid(0),
               dutZero1.clampedLen, dutZero4.clampedLen, dutLib.clampedLen,
               dutZero0.concatLen, dutZero4.concatLen,
               pack(dutLib.emptyPack0Static), dutLib.zeroRowTransLen, concTransLen);
      st <= 2;
   endrule

   rule r2 (st == 2);
      $display("s2: div=%0d quad=%0d nestDep=%0d share=%0d,%0d log=%0d takeAt=%0d",
               dutDiv7.sel(5), dutQuad4.selQuad(2), dutNestDep.selNested(2, 3),
               pack(dutShare.sel(2)), pack(dutShare.selLet(2)),
               dutArith.selLogDyn(2), dutLib.takeAtValid(1));
      $display("t2: ten=%0d ch=%0d adv=%02h bnd=%02h,%02h,%02h,%02h sten=%0d,%0d,%0d",
               dutTen.sel(0), dutChain12.sel(12'hAAA, 2), dutAdv.sel(0),
               dutBnd10.rot0(8'h77), dutBnd10.rotR0(8'h77),
               dutBnd10.shiftN0(8'h77, 8'h99), dutBnd10.app0(8'h77, 8'h55),
               dutSten1.at(8'h05, 0), dutSten2.at(16'h0201, 0), dutSten4.at(32'h04030201, 0));
      st <= 3;
   endrule

   rule r3 (st == 3);
      $display("s3: div=%0d quad=%0d log=%0d ten=%0d ch=%0d adv=%02h sten=%0d,%0d",
               dutDiv7.sel(6), dutQuad4.selQuad(3), dutArith.selLogDyn(3),
               dutTen.sel(5), dutChain12.sel(12'hFFF, 1), dutAdv.sel(3),
               dutSten2.at(16'h0201, 1), dutSten4.at(32'h04030201, 1));
      st <= 4;
   endrule

   rule r4 (st == 4);
      $display("s4: log=%0d ten=%0d sten=%0d",
               dutArith.selLogDyn(4), dutTen.sel(9), dutSten4.at(32'h04030201, 2));
      st <= 5;
   endrule

   rule r5 (st == 5);
      $display("s5: tenMiss=%02h sten=%0d",
               dutTen.sel(11), dutSten4.at(32'h04030201, 3));
      $finish(0);
   endrule
endmodule
