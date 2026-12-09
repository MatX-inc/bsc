// Folding a symbolic-length Vector with a non-associative operator -> G0143.
import Vector::*;

interface BadFoldIfc#(numeric type n, numeric type w);
   method Bit#(w) subFold(Vector#(n, Bit#(w)) v);
endinterface

(* synthesize *)
module mkBadSymFold(BadFoldIfc#(n, w))
   provisos (Add#(1, _n, n), Add#(1, _w, w));
   function Bit#(w) sub2(Bit#(w) x, Bit#(w) y) = x - y;
   method Bit#(w) subFold(Vector#(n, Bit#(w)) v) = fold(sub2, v);
endmodule
