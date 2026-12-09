// PrimArrayDynUpdate with symbolic index width -> G0143.
import Vector::*;

interface DynUpdIfc#(numeric type w);
   method Action upd(Bit#(w) idx, Bit#(8) val);
   method Bit#(8) rd(Bit#(2) idx);
endinterface

(* synthesize *)
module mkBadDynUpd(DynUpdIfc#(w));
   Reg#(Vector#(4, Bit#(8))) r <- mkReg(replicate(0));
   method Action upd(Bit#(w) idx, Bit#(8) val);
      Vector#(4, Bit#(8)) v = r;
      v[idx] = val;
      r <= v;
   endmethod
   method Bit#(8) rd(Bit#(2) idx) = r[idx];
endmodule
