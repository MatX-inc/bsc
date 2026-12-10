// Regression tests for PR #481 whole-stack review findings:
// - 481-B1: negated index-independent condition (!flag ? v[i] : 0) must not swap arms
// - 481-H1: narrow Bit#(TLog#(n)) masked-write fusion must not truncate exclusive bound len (4 in 2 bits)
// - 481-H3: empty Boolean reduction (n = 0) over guarded FIFO read must stay ready when FIFO is empty

import Vector::*;
import FIFO::*;

interface NegIndepIfc#(numeric type n, numeric type w);
   method Bit#(TMul#(n, w)) masked(Bool flag, Bit#(TMul#(n, w)) raw);
endinterface

(* synthesize *)
module mkNegIndepCond(NegIndepIfc#(n, w))
   provisos (Add#(1, _n, n), Add#(1, _w, w), Mul#(n, w, nw));
   method Bit#(nw) masked(Bool flag, Bit#(nw) raw);
      Vector#(n, Bit#(w)) v = unpack(raw);
      function Bit#(w) sel(Integer i) = (!flag) ? v[i] : 0;
      Vector#(n, Bit#(w)) out = genWith(sel);
      return pack(out);
   endmethod
endmodule

interface NarrowTagUpdIfc#(numeric type n, numeric type k);
   method Bit#(TMul#(n, 8)) upd(Bit#(TMul#(n, 8)) raw, Bit#(k) key, Bit#(8) newVal);
endinterface

(* synthesize *)
module mkNarrowTagUpd(NarrowTagUpdIfc#(n, k))
   provisos (Add#(1, _n, n), Add#(1, _k, k), Log#(n, k), Mul#(n, 8, n8));
   method Bit#(n8) upd(Bit#(n8) raw, Bit#(k) key, Bit#(8) newVal);
      Vector#(n, Bit#(8)) v = unpack(raw);
      function Bit#(8) f(Integer i);
         Bit#(k) tag = fromInteger(i);
         return (tag == key) ? newVal : v[i];
      endfunction
      Vector#(n, Bit#(8)) out = genWith(f);
      return pack(out);
   endmethod
endmodule

interface EmptyBoolFifoIfc#(numeric type n);
   method Action enq(Bool b);
   method Bool allFirst();
   method Bool anyFirst();
endinterface

(* synthesize *)
module mkEmptyBoolFifo(EmptyBoolFifoIfc#(n));
   FIFO#(Bool) f <- mkFIFO;
   method Action enq(Bool b) = f.enq(b);
   method Bool allFirst();
      Vector#(n, Bool) v = replicate(f.first);
      return all(id, v);
   endmethod
   method Bool anyFirst();
      Vector#(n, Bool) v = replicate(f.first);
      return any(id, v);
   endmethod
endmodule

(* synthesize *)
module sysSymVecReasoningReviewBSV(Empty);
   NegIndepIfc#(4, 8)     neg4 <- mkNegIndepCond;
   NarrowTagUpdIfc#(4, 2) tag4 <- mkNarrowTagUpd;
   EmptyBoolFifoIfc#(0)   bf0  <- mkEmptyBoolFifo;
   EmptyBoolFifoIfc#(3)   bf3  <- mkEmptyBoolFifo;
   Reg#(Bit#(4))          step <- mkReg(0);

   rule r0 (step == 0);
      // bf0 has empty FIFO: at n=0, allFirst==True and anyFirst==False MUST be ready!
      $display("neg_f=%08h tag0=%08h bf0=%0d,%0d",
               neg4.masked(False, 32'hAABBCCDD),
               tag4.upd(32'h11223344, 2'd0, 8'hFF),
               pack(bf0.allFirst()), pack(bf0.anyFirst()));
      bf3.enq(False);
      step <= 1;
   endrule

   rule r1 (step == 1);
      $display("neg_t=%08h tag3=%08h bf3=%0d,%0d",
               neg4.masked(True,  32'hAABBCCDD),
               tag4.upd(32'h11223344, 2'd3, 8'hEE),
               pack(bf3.allFirst()), pack(bf3.anyFirst()));
      $finish(0);
   endrule
endmodule
