interface Ifc2#(numeric type k);
   method Bool isZero;
endinterface

(* synthesize *)
module mkInner(Ifc2#(k));
   Bit#(32) kv = fromInteger(valueOf(k));
   method Bool isZero = kv == 0;
endmodule

interface Ifc#(numeric type w);
   method Bool isZero;
   method Bit#(w) get;
endinterface

(* synthesize *)
module mkOuterLog(Ifc#(w));
   Ifc2#(TLog#(w)) i <- mkInner;
   method Bool isZero = i.isZero;
   method Bit#(w) get = 0;
endmodule

(* synthesize *)
module mkOuterDiv(Ifc#(w));
   Ifc2#(TDiv#(8, w)) i <- mkInner;
   method Bool isZero = i.isZero;
   method Bit#(w) get = 0;
endmodule

module sysLogZero(Empty);
   Ifc#(0) o <- mkOuterLog;
   rule x;
      $display("%b", o.isZero);
      $finish(0);
   endrule
endmodule

module sysDivZero(Empty);
   Ifc#(0) o <- mkOuterDiv;
   rule x;
      $display("%b", o.isZero);
      $finish(0);
   endrule
endmodule
