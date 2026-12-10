import Vector::*;

interface BadVecDynIdxIfc#(numeric type w);
   method Bit#(8) rd(Bit#(w) idx);
   method Action wr(Bit#(w) idx, Bit#(8) val);
endinterface

(* synthesize *)
module mkBadVecDynIdx(BadVecDynIdxIfc#(w));
   Vector#(4, Reg#(Bit#(8))) regs <- replicateM(mkReg(0));
   method Bit#(8) rd(Bit#(w) idx) = regs[idx];
   method Action wr(Bit#(w) idx, Bit#(8) val);
      regs[idx] <= val;
   endmethod
endmodule
