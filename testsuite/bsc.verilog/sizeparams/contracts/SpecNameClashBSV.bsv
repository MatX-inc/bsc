interface L#(numeric type w);
   method Bit#(w) get();
endinterface

(* synthesize *)
module mkLeaf(L#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) r <- mkReg(5);
   method get = r;
endmodule

(* synthesize *)
module mkLeaf_s_8(L#(8));
   Reg#(Bit#(8)) r <- mkReg(9);
   method get = r;
endmodule

(* synthesize *)
module sysClashA(Empty);
   L#(8) a <- mkLeaf;
   L#(8) b <- mkLeaf_s_8;
   rule x;
      $display("%h %h", a.get, b.get);
      $finish(0);
   endrule
endmodule

(* synthesize *)
module sysClashB(Empty);
   L#(8) b <- mkLeaf_s_8;
   L#(8) a <- mkLeaf;
   rule x;
      $display("%h %h", a.get, b.get);
      $finish(0);
   endrule
endmodule
