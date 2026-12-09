package SymNumReviewBSV;

import Counter::*;

// 1. mod(12, valueOf(w)) == 0 and mod(4, -valueOf(w)) == 0 must not fold to False
interface ModZeroIfc#(numeric type w);
   method Bool isMult12;
   method Bool isMultNeg4;
endinterface

(* synthesize *)
module mkModZeroCheck(ModZeroIfc#(w));
   method Bool isMult12   = (mod(12, valueOf(w)) == 0);
   method Bool isMultNeg4 = (mod(4, 0 - valueOf(w)) == 0);
endmodule

// 2. Signed abs inside bit-extract index x[abs(valueOf(w) - 7)]
interface AbsIdxIfc#(numeric type w);
   method Bit#(1) getBit(Bit#(8) x);
endinterface

(* synthesize *)
module mkAbsBitIdx(AbsIdxIfc#(w));
   method Bit#(1) getBit(Bit#(8) x) = x[abs(valueOf(w) - 7)];
endmodule

// 3. Exact signed 64-bit minimum (-9223372036854775808) in comparisons and division by 2
interface SignedMinIfc#(numeric type w);
   method Bool isMin64;
   method Int#(64) halfMin64;
endinterface

(* synthesize *)
module mkSignedMinCmp(SignedMinIfc#(w));
   method Bool isMin64 = (valueOf(w) - 9223372036854775813) == -9223372036854775808;
   method Int#(64) halfMin64 = fromInteger(quot(valueOf(w) - 9223372036854775813, 2));
endmodule

// 4. Finite concrete-bounded recursion and constant-bound loops with symbolic comparisons
interface FiniteLoopIfc#(numeric type w);
   method Bool inRange10;
   method Bit#(8) chunks9;
   method Bit#(8) chunks24;
endinterface

(* synthesize *)
module mkFiniteLoopRec(FiniteLoopIfc#(w));
   function Bool matchK(Integer k);
      if (k == 0) return False;
      else return (valueOf(w) == k) ? True : matchK(k - 1);
   endfunction

   Integer n9 = 0;
   for (Integer i = 0; i < 9; i = i + 1)
      if (valueOf(w) > 4 * i) n9 = n9 + 1;

   Integer n24 = 0;
   for (Integer i = 0; i < 24; i = i + 1)
      n24 = n24 + ((valueOf(w) > 4 * i) ? 1 : 0);

   method Bool inRange10 = matchK(10);
   method Bit#(8) chunks9 = fromInteger(n9);
   method Bit#(8) chunks24 = fromInteger(n24);
endmodule

// 5. Guarded symbolic Integer branches (zero divisor, log2 domain, narrowing, statement if, shared cell)
interface GuardedBranchIfc#(numeric type w);
   method Bit#(8) safeQuot;
   method Bit#(8) safeLog;
   method UInt#(8) safeUInt;
   method Bit#(8) safeStmt;
   method Bool sharedCell;
endinterface

(* synthesize *)
module mkGuardedBranch(GuardedBranchIfc#(w));
   Integer vw = valueOf(w);
   Integer n = vw - 4;
   Integer qStmt = 0;
   if (n != 0) qStmt = quot(100, n);
   Bool b = (vw < 2);

   method Bit#(8) safeQuot = fromInteger((vw == 1) ? 0 : quot(8, vw - 1));
   method Bit#(8) safeLog  = fromInteger((n >= 1) ? log2(n) : 0);
   method UInt#(8) safeUInt = (n >= 0) ? fromInteger(n) : 0;
   method Bit#(8) safeStmt = fromInteger(qStmt);
   method Bool sharedCell = (vw == 0) ? b : !b;
endmodule

// 6. Depth-12 alternating Integer max/min over independent parameters (O(n) evalItv)
interface DeepAltIfc#(numeric type a, numeric type b, numeric type c);
   method Bit#(32) val;
endinterface

(* synthesize *)
module mkDeepAltMinMax(DeepAltIfc#(a, b, c));
   Integer va = valueOf(a);
   Integer vb = valueOf(b);
   Integer vc = valueOf(c);
   Integer x = va;
   for (Integer i = 0; i < 6; i = i + 1) begin
      x = max(x + 1, vb);
      x = min(x + 1, vc);
   end
   method Bit#(32) val = fromInteger(x);
endmodule

// 7. $clog2 over signed div must emit localparam helpers (never wire nets)
interface LogSignedDivIfc#(numeric type w);
   method Bit#(32) logSigned;
endinterface

(* synthesize *)
module mkLogSignedDiv(LogSignedDivIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(32) logSigned = fromInteger(log2(div(10 - valueOf(w), 2)));
endmodule

// 8. Canonicalized linear comparison (w - 4 < 0 vs w >= 4): 0 G0010/G0036/G0117 in Yices & STP
interface SatDiffIfc#(numeric type w);
   method Bit#(8) get;
endinterface

(* synthesize *)
module mkSatSignedDiff(SatDiffIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(8)) rg <- mkReg(0);
   rule r1 (valueOf(w) - 4 < 0); rg <= 8'h11; endrule
   rule r2 (valueOf(w) >= 4);    rg <= 8'h22; endrule
   method Bit#(8) get = rg;
endmodule

// 9. Small concrete exponents (w ** 2, (w - 1) ** 3) and 1 ** w
interface SymExpIfc#(numeric type w);
   method Bit#(32) sq;
   method Bit#(32) cubeM1;
   method Bit#(8) onePow;
endinterface

(* synthesize *)
module mkSymExpSmall(SymExpIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(32) sq     = fromInteger(valueOf(w) ** 2);
   method Bit#(32) cubeM1 = fromInteger((valueOf(w) - 1) ** 3);
   method Bit#(8)  onePow = fromInteger(1 ** valueOf(w));
endmodule

// 10. Signed div/mod/quot/rem with negative constants in 64-bit submodule parameter overrides
interface NegConstParamIfc#(numeric type w);
   method Int#(64) cMod;
   method Int#(64) cRem;
   method Int#(64) cDiv;
   method Int#(64) cQuot;
endinterface

(* synthesize *)
module mkNegConstParamDiv(NegConstParamIfc#(w));
   Counter#(64) cm <- mkCounter(fromInteger(mod(valueOf(w) - 100, -7)));
   Counter#(64) cr <- mkCounter(fromInteger(rem(valueOf(w) - 100, -7)));
   Counter#(64) cd <- mkCounter(fromInteger(div(valueOf(w) - 100, -3)));
   Counter#(64) cq <- mkCounter(fromInteger(quot(-100, valueOf(w) - 3)));
   method Int#(64) cMod  = unpack(cm.value);
   method Int#(64) cRem  = unpack(cr.value);
   method Int#(64) cDiv  = unpack(cd.value);
   method Int#(64) cQuot = unpack(cq.value);
endmodule

// 11. 5-level nested signed div in a register reset parameter (linear localparam CSE)
interface NestedDivIfc#(numeric type w);
   method Int#(16) v;
endinterface

(* synthesize *)
module mkNestedDivParam(NestedDivIfc#(w));
   Reg#(Int#(16)) r <- mkReg(fromInteger(
      div(div(div(div(div(valueOf(w) - 100, 3), 3), 3), 3), 3)));
   method Int#(16) v = r;
endmodule

(* synthesize *)
module sysSymNumReviewBSV(Empty);
   ModZeroIfc#(3) mz3 <- mkModZeroCheck;
   ModZeroIfc#(2) mz2 <- mkModZeroCheck;
   ModZeroIfc#(5) mz5 <- mkModZeroCheck;

   AbsIdxIfc#(5) ai5 <- mkAbsBitIdx;
   AbsIdxIfc#(9) ai9 <- mkAbsBitIdx;

   SignedMinIfc#(5) sm5 <- mkSignedMinCmp;
   SignedMinIfc#(7) sm7 <- mkSignedMinCmp;

   FiniteLoopIfc#(3)   fl3   <- mkFiniteLoopRec;
   FiniteLoopIfc#(10)  fl10  <- mkFiniteLoopRec;
   FiniteLoopIfc#(15)  fl15  <- mkFiniteLoopRec;
   FiniteLoopIfc#(64)  fl64  <- mkFiniteLoopRec;
   FiniteLoopIfc#(100) fl100 <- mkFiniteLoopRec;

   GuardedBranchIfc#(0)  gb0  <- mkGuardedBranch;
   GuardedBranchIfc#(1)  gb1  <- mkGuardedBranch;
   GuardedBranchIfc#(2)  gb2  <- mkGuardedBranch;
   GuardedBranchIfc#(3)  gb3  <- mkGuardedBranch;
   GuardedBranchIfc#(4)  gb4  <- mkGuardedBranch;
   GuardedBranchIfc#(9)  gb9  <- mkGuardedBranch;
   GuardedBranchIfc#(10) gb10 <- mkGuardedBranch;

   DeepAltIfc#(2, 10, 8) da <- mkDeepAltMinMax;
   LogSignedDivIfc#(2) lsd2 <- mkLogSignedDiv;
   LogSignedDivIfc#(4) lsd4 <- mkLogSignedDiv;
   SatDiffIfc#(3) sd3 <- mkSatSignedDiff;
   SatDiffIfc#(4) sd4 <- mkSatSignedDiff;
   SymExpIfc#(4) se4 <- mkSymExpSmall;
   NegConstParamIfc#(5) ncp5 <- mkNegConstParamDiv;
   NestedDivIfc#(7) nd7 <- mkNestedDivParam;
   NestedDivIfc#(400) nd400 <- mkNestedDivParam;

   Reg#(Bit#(2)) step <- mkReg(0);

   rule s0 (step == 0);
      step <= 1;
   endrule

   rule s1 (step == 1);
      $display("mz=%b,%b %b,%b %b,%b ai=%b,%b",
               mz3.isMult12, mz3.isMultNeg4,
               mz2.isMult12, mz2.isMultNeg4,
               mz5.isMult12, mz5.isMultNeg4,
               ai5.getBit(8'h04), ai9.getBit(8'h04));
      $display("sm=%b,%0d %b,%0d fl=%b,%b,%0d,%0d,%0d,%0d",
               sm5.isMin64, sm5.halfMin64, sm7.isMin64, sm7.halfMin64,
               fl3.inRange10, fl15.inRange10,
               fl10.chunks9, fl64.chunks9, fl10.chunks24, fl100.chunks24);
      $display("gb q=%0d,%0d l=%0d,%0d u=%0d,%0d st=%0d,%0d sh=%b,%b,%b",
               gb1.safeQuot, gb3.safeQuot,
               gb4.safeLog, gb9.safeLog,
               gb2.safeUInt, gb10.safeUInt,
               gb4.safeStmt, gb9.safeStmt,
               gb0.sharedCell, gb1.sharedCell, gb2.sharedCell);
      $display("misc da=%0d lsd=%0d,%0d sd=%02h,%02h exp=%0d,%0d,%0d ncp=%0d,%0d,%0d,%0d nd=%0d,%0d",
               da.val, lsd2.logSigned, lsd4.logSigned,
               sd3.get, sd4.get,
               se4.sq, se4.cubeM1, se4.onePow,
               ncp5.cMod, ncp5.cRem, ncp5.cDiv, ncp5.cQuot,
               nd7.v, nd400.v);
      $finish(0);
   endrule
endmodule

endpackage
