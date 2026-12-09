interface Ifc#(numeric type w);
   method Bit#(w) pass(Bit#(w) x);
endinterface

(* synthesize *)
module mkBadSynthPass(Ifc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) r <- mkReg(0);
   method Bit#(w) pass(Bit#(w) x) = r ^ x;
endmodule
