interface Ifc#(numeric type n);
   method Bit#(n) get();
endinterface

(* synthesize *)
module mkBadSizePortClash#(Bit#(n) n)(Ifc#(n));
   method Bit#(n) get() = n;
endmodule
