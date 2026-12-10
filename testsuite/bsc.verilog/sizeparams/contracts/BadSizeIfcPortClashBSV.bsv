interface Ifc#(numeric type w);
   (* result = "w" *)
   method Bit#(w) get();
endinterface

(* synthesize *)
module mkBadSizeIfcPortClash(Ifc#(w));
   method Bit#(w) get() = 0;
endmodule
