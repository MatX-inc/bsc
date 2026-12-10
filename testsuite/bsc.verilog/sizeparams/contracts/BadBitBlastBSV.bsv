interface Ifc#(numeric type w);
   method Bit#(w) pass(Bit#(w) x);
endinterface

(* synthesize, bit_blast *)
module mkBadBitBlast(Ifc#(w));
   method Bit#(w) pass(Bit#(w) x) = x;
endmodule
