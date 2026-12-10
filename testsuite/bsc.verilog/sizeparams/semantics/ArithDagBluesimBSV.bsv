// Bluesim constant-folding width masking, deep parameter DAG scaling, and
// wide (>64-bit) specialization codegen tests.

interface ArithIfc#(numeric type w);
   method Bit#(32) calc();
   method Bit#(8) calc8();
   method Bit#(w) id(Bit#(w) x);
endinterface

(* synthesize *)
module mkArith(ArithIfc#(w));
   Bit#(32) wv = fromInteger(valueOf(w));
   Bit#(8)  w8 = fromInteger(valueOf(w));
   Bit#(32) a = (wv - 32'd8) >> 1;
   Bit#(32) b = zeroExtend(pack(wv < 32'd3));
   Bit#(32) c = wv / 32'd2;
   Bit#(32) d = zeroExtend(pack((wv - 32'd8) == 32'hFFFFFFFC));
   Bit#(8)  e = (w8 * 8'd64) >> 4;
   method Bit#(32) calc() = a ^ (b << 8) ^ (c << 16) ^ (d << 24);
   method Bit#(8) calc8() = e;
   method Bit#(w) id(Bit#(w) x) = x;
endmodule

(* synthesize *)
module mkArith4(ArithIfc#(4));
   Bit#(32) wv = 32'd4;
   Bit#(8)  w8 = 8'd4;
   Bit#(32) a = (wv - 32'd8) >> 1;
   Bit#(32) b = zeroExtend(pack(wv < 32'd3));
   Bit#(32) c = wv / 32'd2;
   Bit#(32) d = zeroExtend(pack((wv - 32'd8) == 32'hFFFFFFFC));
   Bit#(8)  e = (w8 * 8'd64) >> 4;
   method Bit#(32) calc() = a ^ (b << 8) ^ (c << 16) ^ (d << 24);
   method Bit#(8) calc8() = e;
   method Bit#(4) id(Bit#(4) x) = x;
endmodule

// 30-level parameter-rooted XOR-shift DAG: must stay O(N) in both Verilog
// (AOpt inlining bound) and Bluesim (SimExpand lazy specialization map).
interface DagIfc#(numeric type w);
   method Bit#(32) out();
   method Bit#(w) pass(Bit#(w) x);
endinterface

(* synthesize *)
module mkDag30(DagIfc#(w));
   Bit#(32) x = fromInteger(valueOf(w));
   for (Integer i = 0; i < 30; i = i + 1)
      x = x ^ (x >> 1) ^ 32'h1;
   method Bit#(32) out() = x;
   method Bit#(w) pass(Bit#(w) v) = v;
endmodule

// Narrow (UInt64) and wide (UWide > 64-bit) specialization + -sim -c emission.
interface LeafIfc#(numeric type w);
   method Action set(Bit#(w) v);
   method Bit#(w) get();
endinterface

(* synthesize *)
module mkLeafWide(LeafIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) r <- mkReg(0);
   method Action set(Bit#(w) v);
      r <= v;
   endmethod
   method Bit#(w) get() = r;
endmodule

(* synthesize *)
module sysArithDagBluesimBSV(Empty);
   ArithIfc#(4) a_poly <- mkArith;
   ArithIfc#(4) a_conc <- mkArith4;
   DagIfc#(17) dag17 <- mkDag30;
   LeafIfc#(8) l8 <- mkLeafWide;
   LeafIfc#(70) l70 <- mkLeafWide;
   Reg#(Bit#(2)) step <- mkReg(0);

   rule s0 (step == 0);
      l8.set(8'hA5);
      l70.set(70'h2A_FEDC_BA98_7654_3210);
      step <= 1;
   endrule

   rule s1 (step == 1);
      $display("arith_match=%0d poly=%08h:%02h conc=%08h:%02h dag17=%08h l8=%02h l70=%018h",
               pack(a_poly.calc == a_conc.calc && a_poly.calc8 == a_conc.calc8),
               a_poly.calc, a_poly.calc8, a_conc.calc, a_conc.calc8,
               dag17.out, l8.get, l70.get);
      $finish(0);
   endrule
endmodule
