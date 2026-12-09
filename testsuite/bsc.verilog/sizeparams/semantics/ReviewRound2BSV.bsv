package ReviewRound2BSV;

// 1. Coupled and nonlinear provisos without rewriting declared Verilog parameters
interface HalfIfc#(numeric type w);
   method Action setHalves(Bit#(w) x);
   method Bit#(w) getAcc;
   method Bit#(w) dupHalf;
endinterface

(* synthesize *)
module mkHalf(HalfIfc#(w))
   provisos (Add#(1, _w, w), Div#(w, 2, k), Add#(k, k, w));
   Reg#(Bit#(k)) lo <- mkReg(0);
   Reg#(Bit#(k)) hi <- mkReg(0);
   Reg#(Bit#(w)) acc <- mkReg(0);

   rule rEq (acc == {hi, lo});
      acc <= acc + 1;
   endrule
   rule rNeq (acc != {hi, lo});
      acc <= {hi, lo};
   endrule

   method Action setHalves(Bit#(w) x);
      hi <= truncateLSB(x);
      lo <= truncate(x);
   endmethod
   method Bit#(w) getAcc = acc;
   method Bit#(w) dupHalf = {hi, lo};
endmodule

interface MatIfc#(numeric type a, numeric type b);
   method Bit#(16) flat(Bit#(a) r0, Bit#(b) c0);
endinterface

(* synthesize *)
module mkMat(MatIfc#(a, b))
   provisos (Add#(1, _a, a), Add#(1, _b, b), Mul#(a, b, 16));
   Reg#(Bit#(TMul#(a, b))) r <- mkReg(0);
   Reg#(Bit#(16)) mask16 <- mkReg(16'hABCD);

   rule rEq (r == mask16);
      r <= 0;
   endrule
   rule rNeq (r != mask16);
      r <= r + 1;
   endrule

   method Bit#(16) flat(Bit#(a) r0, Bit#(b) c0) =
      (r ^ mask16) + zeroExtend(lsb(r0)) + zeroExtend(lsb(c0));
endmodule

interface Max8Ifc#(numeric type a, numeric type b);
   method Bit#(8) get;
   method Action set(Bit#(TMax#(a, b)) x);
endinterface

(* synthesize *)
module mkMax8(Max8Ifc#(a, b))
   provisos (Add#(1, _a, a), Add#(1, _b, b), Max#(a, b, 8));
   Reg#(Bit#(TMax#(a, b))) r <- mkReg(0);
   Reg#(Bit#(8)) m8 <- mkReg(8'h55);
   method Bit#(8) get = r ^ m8;
   method Action set(Bit#(TMax#(a, b)) x);
      r <= x;
   endmethod
endmodule

// NumEq#(a, b) collapses to a single Verilog parameter using first-declared name `a`.
interface EqABIfc#(numeric type a, numeric type b);
   method Bit#(a) get(Bit#(b) x);
endinterface

(* synthesize *)
module mkEqAB(EqABIfc#(a, b)) provisos (NumEq#(a, b));
   method Bit#(a) get(Bit#(b) x) = x;
endmodule

// 2. 64-bit intermediate & formal width bounds and verified quadratic default (257)
interface MinMulIfc#(numeric type w);
   method Bit#(TAdd#(1, TMin#(100, TMul#(w, w)))) get(Bit#(TAdd#(1, TMin#(100, TMul#(w, w)))) x);
endinterface

(* synthesize *)
module mkMinMul(MinMulIfc#(w));
   method get(x) = x + 1;
endmodule

interface Min1Ifc#(numeric type w);
   method Bit#(TAdd#(1, TMin#(w, 1))) get(Bit#(TAdd#(1, TMin#(w, 1))) x);
endinterface

(* synthesize *)
module mkMin1(Min1Ifc#(w));
   method get(x) = ~x;
endmodule

interface SqDefIfc#(numeric type w);
   method Bit#(TSub#(TMul#(w, w), 66048)) get(Bit#(TSub#(TMul#(w, w), 66048)) x);
endinterface

(* synthesize *)
module mkSqDef(SqDefIfc#(w));
   method get(x) = x;
endmodule

// 3. All-ones fill `'1` inside PrimConcat at k = 0 and k > 0
interface PadOnesIfc#(numeric type w);
   method Bit#(w) padOnes(Bit#(2) x);
endinterface

(* synthesize *)
module mkPadOnes(PadOnesIfc#(w)) provisos (Add#(2, k, w));
   method Bit#(w) padOnes(Bit#(2) x);
      Bit#(k) hi = '1;
      return { hi, x };
   endmethod
endmodule

// 4. SizeOf# over size parameter in register, submodule, and method types
interface SzIfc#(numeric type w);
   method Bit#(TAdd#(1, w)) get;
   method Action put(Bit#(TAdd#(1, w)) x);
endinterface

interface SzMethIfc#(numeric type w);
   method Bit#(SizeOf#(Maybe#(Bit#(w)))) get;
   method Action put(Bit#(TAdd#(1, w)) x);
endinterface

(* synthesize *)
module mkLeafSz(SzIfc#(w));
   Reg#(Bit#(SizeOf#(Maybe#(Bit#(w))))) r <- mkReg(0);
   method get = r;
   method Action put(Bit#(TAdd#(1, w)) x); r <= x; endmethod
endmodule

(* synthesize *)
module mkSubSz(SzIfc#(TAdd#(1, a)));
   SzIfc#(SizeOf#(Maybe#(Bit#(a)))) c <- mkLeafSz;
   method get = c.get;
   method put = c.put;
endmodule

(* synthesize *)
module mkMethSz(SzMethIfc#(w));
   Reg#(Bit#(TAdd#(1, w))) r <- mkReg(0);
   method get = r;
   method Action put(Bit#(TAdd#(1, w)) x); r <= x; endmethod
endmodule

// 5. Struct module arguments with derived Bits over size parameters
typedef struct { Bit#(w) payload; Bit#(4) hdr; } R2Pkt#(numeric type w) deriving (Bits, Eq);
typedef struct { Bit#(x) first; Bit#(y) second; } R2Pair#(numeric type x, numeric type y) deriving (Bits, Eq);

interface Ifc16;
   method Bit#(16) get;
endinterface

interface IfcW#(numeric type w);
   method Bit#(w) get;
endinterface

(* synthesize *)
module mkLeafPkt#(R2Pkt#(w) arg)(Ifc16);
   method get = zeroExtend(arg.hdr) + fromInteger(valueOf(w)) * 16;
endmodule

(* synthesize *)
module mkLeafPktW#(R2Pkt#(w) arg)(IfcW#(w));
   method get = arg.payload;
endmodule

(* synthesize *)
module mkLeafPktX#(R2Pkt#(w) arg, Bit#(w) x)(Ifc16);
   method get = zeroExtend(arg.hdr) + zeroExtend(lsb(x)) + fromInteger(valueOf(w)) * 16;
endmodule

(* synthesize *)
module mkLeafMaybe#(Maybe#(Bit#(w)) arg)(Ifc16);
   method get = fromInteger(valueOf(w)) * 16 + (isValid(arg) ? 1 : 0);
endmodule

(* synthesize *)
module mkLeafPair#(R2Pair#(z, a) arg)(Ifc16);
   method get = fromInteger(valueOf(z)) * 256 + fromInteger(valueOf(a));
endmodule

// 6. Concrete shift-by-0 folding and concrete Bit#(0) value parameter
interface ConcShiftIfc;
   method Bit#(8) sl(Bit#(8) x);
   method Bit#(8) srl(Bit#(8) x);
   method Bit#(8) nibbles(Bit#(4) a, Bit#(4) b);
endinterface

(* synthesize *)
module mkConcreteShiftZero(ConcShiftIfc);
   method Bit#(8) sl(Bit#(8) x) = x << 0;
   method Bit#(8) srl(Bit#(8) x) = x >> 0;
   method Bit#(8) nibbles(Bit#(4) a, Bit#(4) b);
      Bit#(4) v[2] = {a, b};
      Bit#(8) r = 0;
      for (Integer i = 0; i < 2; i = i + 1)
         r = r | (zeroExtend(v[i]) << (4 * i));
      return r;
   endmethod
endmodule

// 7. TAdd#(TSub#(n, 1), 1) and TAdd#(TSub#(n, m), m) type checking in IModule
interface TAddSubIfc#(numeric type n, numeric type m);
   method Bit#(n) f(Bit#(n) x);
   method Bit#(n) g(Bit#(n) x);
endinterface

(* synthesize *)
module mkTAddTSub(TAddSubIfc#(n, m)) provisos (Add#(1, s_, n), Add#(m, _d, n));
   method Bit#(n) f(Bit#(n) x);
      Bit#(TAdd#(s_, 1)) y = x >> 1;
      return y & x;
   endmethod
   method Bit#(n) g(Bit#(n) x);
      Bit#(TAdd#(TSub#(n, m), m)) y = x ^ '1;
      return y;
   endmethod
endmodule

// 8. Narrow dynamic bit-slice a[i:0] into Bit#(4) at w = 1 and w = 8
interface DynExtNarrowIfc#(numeric type w);
   method Bit#(4) take(Bit#(w) a, Bit#(3) i);
endinterface

(* synthesize *)
module mkDynExtractNarrow(DynExtNarrowIfc#(w)) provisos (Add#(1, _w, w));
   method Bit#(4) take(Bit#(w) a, Bit#(3) i) = a[i:0];
endmodule

// 9. Depth-12 alternating TMax/TMin nest (must normalize in linear time/memory)
typedef TMax#(TAdd#(x, 1), b) StepMax#(numeric type x, numeric type b);
typedef TMin#(TAdd#(x, 1), c) StepMin#(numeric type x, numeric type c);
typedef StepMin#(StepMax#(StepMin#(StepMax#(StepMin#(StepMax#(
        StepMin#(StepMax#(StepMin#(StepMax#(StepMin#(StepMax#(a, b), c), b), c), b), c),
        b), c), b), c), b), c) Alt12#(numeric type a, numeric type b, numeric type c);

interface Alt12Ifc#(numeric type a, numeric type b, numeric type c);
   method Bit#(32) v;
endinterface

(* synthesize *)
module mkMaxMinDepth12(Alt12Ifc#(a, b, c));
   method Bit#(32) v = fromInteger(valueOf(Alt12#(a, b, c)));
endmodule

(* synthesize *)
module sysReviewRound2BSV(Empty);
   HalfIfc#(8) h8 <- mkHalf;
   MatIfc#(4, 4) mat <- mkMat;
   Max8Ifc#(3, 8) mx <- mkMax8;
   EqABIfc#(6, 6) eq6 <- mkEqAB;
   MinMulIfc#(10) mm10 <- mkMinMul;
   Min1Ifc#(0) m1_0 <- mkMin1;
   Min1Ifc#(5) m1_5 <- mkMin1;
   SqDefIfc#(257) sq257 <- mkSqDef;
   PadOnesIfc#(2) pad2 <- mkPadOnes;
   PadOnesIfc#(6) pad6 <- mkPadOnes;
   SzIfc#(7) lsz7 <- mkLeafSz;
   SzIfc#(69) lsz69 <- mkLeafSz;
   SzIfc#(8) ssz7 <- mkSubSz;
   SzMethIfc#(7) msz7 <- mkMethSz;
   Ifc16 pktA <- mkLeafPkt(R2Pkt { payload: 8'hAB, hdr: 4'h3 });
   Ifc16 pktB <- mkLeafPkt(R2Pkt { payload: 20'hABCDE, hdr: 4'h5 });
   IfcW#(8) pktW <- mkLeafPktW(R2Pkt { payload: 8'h5A, hdr: 4'h1 });
   Ifc16 pktX <- mkLeafPktX(R2Pkt { payload: 8'hAB, hdr: 4'h3 }, 8'h11);
   Ifc16 mb12 <- mkLeafMaybe(tagged Valid 12'h123);
   Ifc16 pr59 <- mkLeafPair(R2Pair { first: 5'd1, second: 9'd2 });
   ConcShiftIfc cs0 <- mkConcreteShiftZero;
   TAddSubIfc#(8, 3) ts8 <- mkTAddTSub;
   DynExtNarrowIfc#(1) den1 <- mkDynExtractNarrow;
   DynExtNarrowIfc#(8) den8 <- mkDynExtractNarrow;
   Alt12Ifc#(2, 10, 8) alt12 <- mkMaxMinDepth12;

   Reg#(Bit#(2)) step <- mkReg(0);

   rule r0 (step == 0);
      h8.setHalves(8'hA5);
      mx.set(8'h33);
      lsz7.put(8'hD5);
      lsz69.put(70'h3F_0123_4567_89AB_CDEF);
      ssz7.put(9'h15A);
      msz7.put(8'hC3);
      step <= 1;
   endrule

   rule r1 (step == 1);
      $display("prov half=%02h mat=%04h mx=%02h eq=%02h",
               h8.dupHalf, mat.flat(4'h1, 4'h2), mx.get, eq6.get(6'h2B));
      $display("bnds mm=%026h m1=%b,%b sq=%b pad=%b,%b",
               mm10.get(101'h1_2345_6789_ABCD_EF01_2345_6788),
               m1_0.get(1'b0), m1_5.get(2'b01), sq257.get(1'b1),
               pad2.padOnes(2'b10), pad6.padOnes(2'b10));
      $display("szof l7=%02h l69=%018h s7=%03h m7=%02h",
               lsz7.get, lsz69.get, ssz7.get, msz7.get);
      $display("sarg a=%04h b=%04h w=%02h x=%04h m=%04h p=%04h sh=%02h,%02h,%02h",
               pktA.get, pktB.get, pktW.get, pktX.get, mb12.get, pr59.get,
               cs0.sl(8'h5C), cs0.srl(8'h5C), cs0.nibbles(4'hA, 4'hB));
      $display("r2b ts=%02h,%02h den=%h,%h alt=%0d",
               ts8.f(8'hFF), ts8.g(8'hA5),
               den1.take(1'b1, 3'd0), den8.take(8'hFD, 3'd3),
               alt12.v);
      step <= 2;
   endrule

   rule r2 (step == 2);
      $display("r2c den=%h,%h",
               den1.take(1'b0, 3'd0), den8.take(8'hFD, 3'd2));
      $finish(0);
   endrule
endmodule

endpackage
