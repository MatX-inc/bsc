import "BDPI" function Bit#(w) c_id(Bit#(w) x);

interface Ifc#(numeric type w);
   method Bit#(w) apply(Bit#(w) x);
endinterface

(* synthesize *)
module mkBadBdpiDpi(Ifc#(w));
   method Bit#(w) apply(Bit#(w) x) = c_id(x);
endmodule
