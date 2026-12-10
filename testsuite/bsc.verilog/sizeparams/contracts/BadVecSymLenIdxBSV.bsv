// Dynamic indexing into a Vector of symbolic length -> G0143 at user source position.
import Vector::*;

interface SymLenIfc#(numeric type n);
   method Bit#(8) sel(Bit#(TLog#(n)) i);
endinterface

(* synthesize *)
module mkBadSymLenIdx(SymLenIfc#(n))
   provisos (Add#(1, _n, n));
   Reg#(Vector#(n, Bit#(8))) r <- mkRegU;
   method Bit#(8) sel(Bit#(TLog#(n)) i);
      return r[i];
   endmethod
endmodule
