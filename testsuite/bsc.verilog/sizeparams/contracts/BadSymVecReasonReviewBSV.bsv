// Contract regressions for PR #481:
// 1. Narrow tag `Bit#(2) tag = fromInteger(i)` over unconstrained symbolic `n`
//    can wrap/alias (e.g. n = 8), so O(1) single-lane fusion must refuse -> G0143.
// 2. Unproven split `i < valueOf(k)` with independent `n, k` must not construct
//    potentially negative segment lengths `n - k` -> G0143.

import Vector::*;

interface BadWrapTagIfc#(numeric type n);
   method Bit#(TMul#(n, 8)) upd(Bit#(TMul#(n, 8)) raw, Bit#(2) key, Bit#(8) newVal);
endinterface

(* synthesize *)
module mkBadWrapTagUpd(BadWrapTagIfc#(n))
   provisos (Add#(1, _n, n), Mul#(n, 8, n8));
   method Bit#(n8) upd(Bit#(n8) raw, Bit#(2) key, Bit#(8) newVal);
      Vector#(n, Bit#(8)) v = unpack(raw);
      function Bit#(8) f(Integer i);
         Bit#(2) tag = fromInteger(i);
         return (tag == key) ? newVal : v[i];
      endfunction
      Vector#(n, Bit#(8)) out = genWith(f);
      return pack(out);
   endmethod
endmodule

interface BadUnprovenSplitIfc#(numeric type n, numeric type k);
   method Bit#(TMul#(n, 8)) get(Bit#(8) a, Bit#(8) b);
endinterface

(* synthesize *)
module mkBadUnprovenSplit(BadUnprovenSplitIfc#(n, k))
   provisos (Add#(1, _n, n), Mul#(n, 8, n8));
   method Bit#(n8) get(Bit#(8) a, Bit#(8) b);
      function Bit#(8) f(Integer i) = (i < valueOf(k)) ? a : b;
      Vector#(n, Bit#(8)) out = genWith(f);
      return pack(out);
   endmethod
endmodule
