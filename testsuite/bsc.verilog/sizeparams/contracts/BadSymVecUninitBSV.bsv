// Negative regression for 480.22: uninitialized symbolic-length Vector read -> G0028.

import Vector::*;

interface BadUninitIfc#(numeric type n);
   method Bit#(1) rd(Bit#(3) idx);
endinterface

(* synthesize *)
module mkBadUninitRead(BadUninitIfc#(n)) provisos (Add#(1, _n, n));
   method Bit#(1) rd(Bit#(3) idx);
      Vector#(n, Bit#(1)) v;
      if (False) v = replicate(0);
      return v[idx];
   endmethod
endmodule
