package StaleObjTmpl;

interface StaleIfc#(numeric type w);
   method Bit#(w) get;
endinterface

(* synthesize *)
module mkStaleObj(StaleIfc#(w)) provisos (Add#(4, _k, w));
   method Bit#(w) get = 5;
endmodule

(* synthesize *)
module sysStaleObjTmpl(Empty);
   StaleIfc#(8) u <- mkStaleObj;
   rule r;
      $display("tmpl=%0d", u.get);
      $finish(0);
   endrule
endmodule

endpackage
