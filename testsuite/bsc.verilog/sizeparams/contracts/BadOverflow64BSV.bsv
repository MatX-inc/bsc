package BadOverflow64BSV;

interface MinMulIfc#(numeric type w);
   method Bit#(TAdd#(1, TMin#(100, TMul#(w, w)))) get(Bit#(TAdd#(1, TMin#(100, TMul#(w, w)))) x);
endinterface

(* synthesize *)
module mkMinMulBad(MinMulIfc#(w));
   method get(x) = x;
endmodule

interface Min1Ifc#(numeric type w);
   method Bit#(TAdd#(1, TMin#(w, 1))) get(Bit#(TAdd#(1, TMin#(w, 1))) x);
endinterface

(* synthesize *)
module mkMin1Bad(Min1Ifc#(w));
   method get(x) = x;
endmodule

interface SymIfc#(numeric type w);
   method Bit#(w) get;
endinterface

module sysBadMul64(Empty);
   MinMulIfc#(4294967296) m <- mkMinMulBad;
   rule r;
      $display("%h", m.get(0));
      $finish(0);
   endrule
endmodule

module sysBadFormal64(Empty);
   Min1Ifc#(18446744073709551616) m <- mkMin1Bad;
   rule r;
      $display("%h", m.get(0));
      $finish(0);
   endrule
endmodule

module mkBadSymZeroParam#(parameter Bit#(TSub#(w, w)) p)(SymIfc#(w))
   provisos (Add#(1, _w, w));
   method get = 0;
endmodule

// Bounded TLog leaf through bounded parent must preserve TLog#(a) domain req a >= 1.
interface LogLeafIfc#(numeric type a);
   method Bit#(3) get;
endinterface

(* synthesize *)
module mkLogLeaf3(LogLeafIfc#(a));
   method get = fromInteger(valueOf(TLog#(a)));
endmodule

(* synthesize *)
module mkLogMid16(LogLeafIfc#(w)) provisos (Add#(w, x_, 16));
   LogLeafIfc#(w) l <- mkLogLeaf3;
   method get = l.get;
endmodule

module sysBadBoundedLog(Empty);
   LogLeafIfc#(0) m0 <- mkLogMid16;
   rule r;
      $display("%0d", m0.get);
      $finish(0);
   endrule
endmodule

// Symbolic TExp#(e) upper limit e <= 62 (64-bit intermediate width).
(* synthesize *)
module mkTExpTop(SymIfc#(w));
   method get = fromInteger(valueOf(TExp#(TSub#(w, 1))));
endmodule

module sysBadTExp64(Empty);
   SymIfc#(64) t64 <- mkTExpTop;
   rule r;
      $display("%h", t64.get);
      $finish(0);
   endrule
endmodule

// Half-static dynamic bit-slices a[9:i] and a[i:9] must enforce w >= 10 (G0140).
interface HalfDynIfc#(numeric type w);
   method Bit#(4) sl(Bit#(w) a, Bit#(4) i);
endinterface

(* synthesize *)
module mkHalfDynHi(HalfDynIfc#(w)) provisos (Add#(1, _w, w));
   method Bit#(4) sl(Bit#(w) a, Bit#(4) i) = a[9:i];
endmodule

(* synthesize *)
module mkHalfDynLo(HalfDynIfc#(w)) provisos (Add#(1, _w, w));
   method Bit#(4) sl(Bit#(w) a, Bit#(4) i) = a[i:9];
endmodule

module sysBadHalfDynHi(Empty);
   HalfDynIfc#(8) h <- mkHalfDynHi;
   rule r;
      $display("%h", h.sl(8'hA5, 4'd6));
      $finish(0);
   endrule
endmodule

module sysBadHalfDynLo(Empty);
   HalfDynIfc#(8) h <- mkHalfDynLo;
   rule r;
      $display("%h", h.sl(8'hA5, 4'd12));
      $finish(0);
   endrule
endmodule

endpackage
