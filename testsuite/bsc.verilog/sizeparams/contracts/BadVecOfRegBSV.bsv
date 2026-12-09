import Vector::*;

interface Ifc#(numeric type n);
   method Bit#(8) get0();
   method Bit#(n) tag();
endinterface

(* synthesize *)
module mkBadVecOfReg(Ifc#(n));
   Vector#(n, Reg#(Bit#(8))) rs <- replicateM(mkReg(0));
   method Bit#(8) get0() = rs[0];
   method Bit#(n) tag() = 0;
endmodule
