// Packing a transformed symbolic-length Vector into a flat bit vector -> G0143.
import Vector::*;

interface BadPackIfc#(numeric type n);
   method Bit#(TMul#(n, 8)) getInc();
endinterface

(* synthesize *)
module mkBadSymVecPack(BadPackIfc#(n))
   provisos (Add#(1, _n, n));
   Reg#(Vector#(n, Bit#(8))) r <- mkRegU;
   function Bit#(8) inc(Bit#(8) x) = x + 1;
   method Bit#(TMul#(n, 8)) getInc();
      return pack(map(inc, r));
   endmethod
endmodule
