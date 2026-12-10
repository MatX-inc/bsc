// Regression:
// 1. withBranchFacts guards SizeReqs across mutually exclusive size-param arms
//    so mode==1 requiring w>=10 and mode==0 requiring w<=5 do not contradict.
// 2. selWithHwIdx guards element-only SizeReqs on len >= 1 so n = 0 works.
// 3. packArray preserves empty-array and zero-width-element cases at small w.

import Vector::*;
import Array::*;

interface MutExclIfc#(numeric type mode, numeric type w);
   method Bit#(4) get();
endinterface

(* synthesize *)
module mkMutExclBranch(MutExclIfc#(mode, w));
   method Bit#(4) get();
      if (valueOf(mode) == 1) begin
         Bit#(4) x = fromInteger(valueOf(w) - 10);
         return x;
      end else begin
         Bit#(4) y = fromInteger(5 - valueOf(w));
         return y;
      end
   endmethod
endmodule

interface ZeroSelIfc#(numeric type n);
   method Bit#(8) get(Bit#(4) idx);
endinterface

(* synthesize *)
module mkZeroLenDynSel(ZeroSelIfc#(n));
   function Bit#(8) mkElem(Integer i) = fromInteger(valueOf(n) - 1 - i);
   Vector#(n, Bit#(8)) v = genWith(mkElem);
   method Bit#(8) get(Bit#(4) idx) = v[idx];
endmodule

interface PackZeroElemIfc#(numeric type w);
   method Bit#(w) get();
endinterface

(* synthesize *)
module mkPackZeroElem(PackZeroElemIfc#(w));
   method Bit#(w) get();
      Bit#(0) arr[2] = {0, 0};
      return packArray(arr);
   endmethod
endmodule

(* synthesize *)
module sysBranchGuardAndZeroSelBSV(Empty);
   MutExclIfc#(1, 12) m1 <- mkMutExclBranch;
   MutExclIfc#(0, 2)  m0 <- mkMutExclBranch;
   ZeroSelIfc#(0)     z0 <- mkZeroLenDynSel;
   ZeroSelIfc#(4)     z4 <- mkZeroLenDynSel;
   PackZeroElemIfc#(4) pz <- mkPackZeroElem;
   Reg#(Bit#(2))      step <- mkReg(0);

   rule r0 (step == 0);
      let dummy = z0.get(0);
      $display("m1=%0d m0=%0d z4a=%0d pz=%0d z0ok=%0d",
               m1.get(), m0.get(), z4.get(0), pz.get(),
               (dummy == dummy) ? 1 : 0);
      step <= 1;
   endrule

   rule r1 (step == 1);
      $display("z4b=%0d", z4.get(2));
      $finish(0);
   endrule
endmodule
