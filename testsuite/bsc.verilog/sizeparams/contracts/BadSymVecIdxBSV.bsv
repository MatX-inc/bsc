// Negative contract tests for PR #478 review findings:
//   - 478.6: static for-loop over size parameter inside fixed-length Vector
//     expression must report G0142 (not G0143 SPRDynIndexSymLen)
//   - 478.5: unguarded symbolic static array index out of bounds reports G0140
//     with "array index bounds must be valid"
//   - 478.11: dynamic update into a symbolic-length Vector reports G0143

import Vector::*;

interface MisIfc#(numeric type w);
   method Bit#(8) sel(Bit#(w) idx);
endinterface

module mkMisattr(MisIfc#(w))
   provisos (Add#(1, _w, w));
   function Vector#(4, Bit#(8)) buildVec();
      Vector#(4, Bit#(8)) v = replicate(0);
      for (Integer i = 0; i < valueOf(w); i = i + 1)
         v[0] = v[0] + 1;
      return v;
   endfunction
   method Bit#(8) sel(Bit#(w) idx) = buildVec()[idx];
endmodule

interface OobStaticIdxIfc#(numeric type a, numeric type w);
   method Bit#(8) selOob;
endinterface

(* synthesize *)
module mkOobStaticIdx(OobStaticIdxIfc#(a, w))
   provisos (Add#(4, _w, w));
   Vector#(4, Bit#(8)) rom = cons(8'h10, cons(8'h20, cons(8'h30, cons(8'h40, nil))));
   Bit#(w) idx = fromInteger(valueOf(a));
   method Bit#(8) selOob = rom[idx];
endmodule

module sysBadOobStaticIdx(Empty);
   OobStaticIdxIfc#(5, 8) dut <- mkOobStaticIdx;
   rule r;
      $display("%02h", dut.selOob);
      $finish(0);
   endrule
endmodule

interface SymLenUpdIfc#(numeric type n);
   method Action upd(Bit#(TMax#(1, TLog#(n))) idx, Bit#(8) val);
endinterface

module mkBadSymLenUpd(SymLenUpdIfc#(n))
   provisos (Add#(1, _n, n));
   Reg#(Vector#(n, Bit#(8))) r <- mkRegU;
   method Action upd(Bit#(TMax#(1, TLog#(n))) idx, Bit#(8) val);
      Vector#(n, Bit#(8)) v = r;
      v[idx] = val;
      r <= v;
   endmethod
endmodule
