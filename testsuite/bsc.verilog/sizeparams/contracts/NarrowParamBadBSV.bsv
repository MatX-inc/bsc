interface Ifc#(numeric type w);
   method Bit#(8) get;
   method Bit#(w) dummy;
endinterface

(* synthesize *)
module mkNarrow(Ifc#(w));
   Bit#(8) w8 = fromInteger(valueOf(w));
   method Bit#(8) get = w8;
   method Bit#(w) dummy = 0;
endmodule

(* synthesize *)
module sysNarrowBad(Empty);
   Ifc#(300) p <- mkNarrow;
   rule r;
      $display("get=%h", p.get);
      $finish(0);
   endrule
endmodule
