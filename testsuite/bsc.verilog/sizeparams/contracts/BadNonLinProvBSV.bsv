// Non-linear unsolved proviso Mul#(k, k, w) -> T0079.
interface WIfc#(numeric type w);
   method Bit#(w) get;
endinterface

(* synthesize *)
module mkBadNonLinProv#(Bit#(w) x)(WIfc#(w))
   provisos (Mul#(k, k, w));
   method get = x;
endmodule
