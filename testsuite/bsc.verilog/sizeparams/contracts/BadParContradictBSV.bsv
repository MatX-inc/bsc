// Polymorphic parent G0140 contradiction preserving leaf origin position.
interface ChildIfc#(numeric type w);
   method Bit#(w) get;
endinterface

(* synthesize *)
module mkChildMin8(ChildIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) r <- mkReg(128);
   method get = r;
endmodule

(* synthesize *)
module mkParBad(ChildIfc#(w))
   provisos (Add#(1, _w, w), Add#(w, _k, 4));
   ChildIfc#(w) c <- mkChildMin8;
   method get = c.get;
endmodule
