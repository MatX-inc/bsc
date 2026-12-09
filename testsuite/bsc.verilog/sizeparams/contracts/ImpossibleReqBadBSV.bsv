interface Ifc#(numeric type w);
   method Bit#(8) narrowW;
   method Bit#(w) out;
endinterface

(* synthesize *)
module mkImpossibleReq(Ifc#(w)) provisos (Add#(300, a__, w));
   Bit#(8) w8 = fromInteger(valueOf(w));
   method Bit#(8) narrowW = w8;
   method Bit#(w) out = 0;
endmodule
