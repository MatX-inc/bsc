// Instantiating non-register modules in a symbolic-length Vector state array -> G0143.
import Vector::*;
import FIFO::*;

interface BadFifoIfc#(numeric type n, numeric type w);
   method Action enq0(Bit#(w) x);
endinterface

(* synthesize *)
module mkBadVecOfFifo(BadFifoIfc#(n, w))
   provisos (Add#(1, _n, n), Add#(1, _w, w));
   Vector#(n, FIFO#(Bit#(w))) fs <- replicateM(mkFIFO);
   method Action enq0(Bit#(w) x);
      fs[0].enq(x);
   endmethod
endmodule
