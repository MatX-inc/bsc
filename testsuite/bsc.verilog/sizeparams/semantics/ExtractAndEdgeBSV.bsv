// Regressions for non-canonical symbolic extracts, dynamic slices, TSub
// widths, edge size comparisons, and concrete value-parameter modules at 0.

// 1. Non-canonical PrimExtract (hi/lo folded from symbolic bounds).
interface ExtractIfc#(numeric type w);
   method Bit#(w) get(Bit#(TAdd#(w, 4)) x);
   method Bit#(8) getTop(Bit#(TAdd#(w, 8)) x);
endinterface

(* synthesize *)
module mkNonCanonExtract(ExtractIfc#(w));
   method Bit#(w) get(Bit#(TAdd#(w, 4)) x);
      Bit#(TAdd#(w, 4)) shifted = x >> 2;
      return truncate(shifted);
   endmethod
   method Bit#(8) getTop(Bit#(TAdd#(w, 8)) x);
      return truncate(x >> valueOf(w));
   endmethod
endmodule

// 2. Dynamic slice d[lo + 7 : lo] on symbolic-width data.
interface SliceIfc#(numeric type w, numeric type k);
   method Bit#(8) slice(Bit#(w) d, Bit#(k) lo);
endinterface

(* synthesize *)
module mkDynSlice(SliceIfc#(w, k)) provisos (Add#(8, a__, w));
   method Bit#(8) slice(Bit#(w) d, Bit#(k) lo);
      Bit#(w) shifted = d >> lo;
      return truncate(shifted);
   endmethod
endmodule

// 3. TSub#(w, 1) port and register width.
interface SubIfc#(numeric type w);
   method Action set(Bit#(TSub#(w, 1)) v);
   method Bit#(TSub#(w, 1)) get();
endinterface

(* synthesize *)
module mkSubWidth(SubIfc#(w))
   provisos (Add#(2, _w, w));
   Reg#(Bit#(TSub#(w, 1))) r <- mkReg(0);
   method Action set(Bit#(TSub#(w, 1)) v);
      r <= v;
   endmethod
   method Bit#(TSub#(w, 1)) get() = r;
endmodule

// 4. Edge size comparisons at boundary instantiations (w = 1, w = 2, w = n).
interface EdgeIfc#(numeric type w, numeric type n);
   method Bit#(3) flags();
   method Bit#(w) idW(Bit#(w) x);
   method Bit#(n) idN(Bit#(n) x);
endinterface

(* synthesize *)
module mkEdgeCmp(EdgeIfc#(w, n));
   Bit#(32) w32  = fromInteger(valueOf(w));
   Bit#(32) n32  = fromInteger(valueOf(n));
   Bit#(32) logW = fromInteger(valueOf(TLog#(w)));
   Bit#(32) divW = w32 >> 2;
   Bit#(32) diff = w32 - n32;
   method Bit#(3) flags();
      return { pack(logW > 0), pack(divW > 0), pack(w32 > n32 && diff > 0) };
   endmethod
   method Bit#(w) idW(Bit#(w) x) = x;
   method Bit#(n) idN(Bit#(n) x) = x;
endmodule

// 5. Concrete value-parameter-only module instantiated at 0.
interface ValZeroIfc;
   method Bit#(8) get();
endinterface

(* synthesize *)
module mkValParamZero#(parameter Bit#(8) base)(ValZeroIfc);
   Reg#(Bit#(8)) r <- mkReg(base);
   method Bit#(8) get() = r + base;
endmodule

(* synthesize *)
module sysExtractAndEdgeBSV(Empty);
   ExtractIfc#(4) ex4 <- mkNonCanonExtract;
   ExtractIfc#(8) ex8 <- mkNonCanonExtract;
   SliceIfc#(16, 4) sl16 <- mkDynSlice;
   SubIfc#(2) sub2 <- mkSubWidth;
   SubIfc#(6) sub6 <- mkSubWidth;
   EdgeIfc#(1, 1) e11 <- mkEdgeCmp;
   EdgeIfc#(2, 2) e22 <- mkEdgeCmp;
   EdgeIfc#(8, 3) e83 <- mkEdgeCmp;
   ValZeroIfc vz0 <- mkValParamZero(8'd0);
   ValZeroIfc vz7 <- mkValParamZero(8'd7);
   Reg#(Bit#(2)) step <- mkReg(0);

   rule s0 (step == 0);
      sub2.set(1'b1);
      sub6.set(5'h15);
      step <= 1;
   endrule

   rule s1 (step == 1);
      $display("ex=%h,%02h,%02h,%02h sl=%02h sub=%h,%02h edge=%b,%b,%b vz=%02h,%02h",
               ex4.get(8'h3C), ex4.getTop(12'h0D5),
               ex8.get(12'hABC), ex8.getTop(16'h5A12),
               sl16.slice(16'hCAFE, 4'd4),
               sub2.get, sub6.get,
               e11.flags, e22.flags, e83.flags,
               vz0.get, vz7.get);
      $finish(0);
   endrule
endmodule
