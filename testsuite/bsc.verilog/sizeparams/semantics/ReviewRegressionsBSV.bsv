// Comprehensive positive regressions for size-parameterized synthesis:
//   - mkRegFileFull + mkBRAMCore1 (DefP_LocalParam + iverilog -g2001)
//   - value-parameter width preservation across narrow/32/wide (>64-bit)
//   - wide dynamic extract (w = 70), PrimCase symbolic selector, non-exact extract
//   - zeroExtend on TLog#(TExp#(aw)), Maybe#(Bit#(0)) Invalid, Vector#(4, Bit#(w)) packArray
//   - x[0], lsb, msb, zeroExtend, signExtend, -(~1) across widths 10 and 70
//   - x == 0 vs x == 1 disjoint SAT rules (0 G0010 in Yices & STP) + x == 0 && x == '1
//   - coupled proviso Add#(n, n, m), SizeOf#(Pkt#(w)), Ifc#(TSub#(w, 1)),
//     custom Bits#(Custom#(n), n), source param order, alias name restoration,
//     non-colliding flatTypeIdQual (I2#(a, b1) + I2#(ab, 1)).
import RegFile::*;
import BRAMCore::*;
import Vector::*;

// 1. RegFileFull & BRAMCore1 at symbolic data width (exercises DefP_LocalParam).
interface MemIfc#(numeric type w);
   method Action wrRF(Bit#(2) a, Bit#(w) d);
   method Bit#(w) rdRF(Bit#(2) a);
   method Action reqBram(Bool we, Bit#(3) a, Bit#(w) d);
   method Bit#(w) respBram;
endinterface

(* synthesize *)
module mkSymMem(MemIfc#(w))
   provisos (Add#(1, _w, w));
   RegFile#(Bit#(2), Bit#(w)) rf <- mkRegFileFull;
   BRAM_PORT#(Bit#(3), Bit#(w)) bram <- mkBRAMCore1(8, False);
   method Action wrRF(Bit#(2) a, Bit#(w) d) = rf.upd(a, d);
   method Bit#(w) rdRF(Bit#(2) a) = rf.sub(a);
   method Action reqBram(Bool we, Bit#(3) a, Bit#(w) d) = bram.put(we, a, d);
   method Bit#(w) respBram = bram.read;
endmodule

// 2. Value-parameter width preservation, wide dynamic extract, PrimCase symbolic
//    selector, x[0]/lsb/msb/extend/-(~1), zeroExtend TLog#(TExp#(aw)),
//    Maybe#(Bit#(0)) Invalid, and packed Vector#(4, Bit#(w)) port.
interface BitOpsIfc#(numeric type w, numeric type aw);
   method Bit#(w) getParam;
   method Bit#(100) getWideParam;
   method Bit#(8) dynExt(Bit#(w) d, Bit#(w) lo);
   method Bit#(8) symCase(Bit#(w) sel);
   method Bit#(4) bitOps(Bit#(w) x);
   method Bit#(TAdd#(w, 2)) zExt(Bit#(w) x);
   method Bit#(TAdd#(w, 2)) sExt(Bit#(w) x);
   method Bit#(w) negNot1;
   method Bit#(TLog#(TExp#(aw))) logExpExt(Bit#(aw) a);
   method Maybe#(Bit#(0)) mkInv;
   method Vector#(4, Bit#(w)) revVec(Vector#(4, Bit#(w)) v);
endinterface

(* synthesize *)
module mkSymBitOps#(parameter Bit#(w) pv, parameter Bit#(100) wpv)(BitOpsIfc#(w, aw))
   provisos (Add#(8, _k, w), Add#(1, _aw, aw), Add#(a__, aw, TLog#(TExp#(aw))));
   method Bit#(w) getParam = pv;
   method Bit#(100) getWideParam = wpv;
   method Bit#(8) dynExt(Bit#(w) d, Bit#(w) lo) = truncate(d >> lo);
   method Bit#(8) symCase(Bit#(w) sel);
      case (sel)
         0:       return 8'h10;
         1:       return 8'h20;
         5:       return 8'h50;
         default: return 8'hEE;
      endcase
   endmethod
   method Bit#(4) bitOps(Bit#(w) x) = { x[0], lsb(x), msb(x), pack(x == '1) };
   method Bit#(TAdd#(w, 2)) zExt(Bit#(w) x) = zeroExtend(x);
   method Bit#(TAdd#(w, 2)) sExt(Bit#(w) x) = signExtend(x);
   method Bit#(w) negNot1 = -(~1);
   method Bit#(TLog#(TExp#(aw))) logExpExt(Bit#(aw) a) = zeroExtend(a);
   method Maybe#(Bit#(0)) mkInv = tagged Invalid;
   method Vector#(4, Bit#(w)) revVec(Vector#(4, Bit#(w)) v) = reverse(v);
endmodule

// 3. SAT disjointness (x == 0 vs x == 1 -> 0 G0010 in Yices & STP) and
//    x == 0 && x == '1 soundness (false for all w >= 1, checked at w = 1 and w = 8).
interface SatEdgeIfc#(numeric type w);
   method Action setX(Bit#(w) v);
   method Bit#(8) getTag;
   method Bool eqZeroAndAllOnes(Bit#(w) v);
endinterface

(* synthesize *)
module mkSatEdge(SatEdgeIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) x <- mkReg(0);
   Reg#(Bit#(8)) tag <- mkReg(0);

   rule rZero (x == 0);
      tag <= 8'hA0;
   endrule
   rule rOne (x == 1);
      tag <= 8'hA1;
   endrule

   method Action setX(Bit#(w) v);
      x <= v;
   endmethod
   method Bit#(8) getTag = tag;
   method Bool eqZeroAndAllOnes(Bit#(w) v) = (v == 0) && (v == '1);
endmodule

// 4. Proviso & GenWrap ergonomics: coupled Add#(n, n, m), SizeOf#(Pkt#(w)),
//    Ifc#(TSub#(w, 1)), custom Bits#(Custom#(n), n), source parameter order,
//    alias name restoration, and non-colliding flatTypeIdQual.
typedef struct { Bit#(w) payload; Bit#(4) hdr; } Pkt#(numeric type w) deriving (Bits, Eq);
typedef struct { Bit#(8) x; } CustomBits#(numeric type n);
instance Bits#(CustomBits#(n), n) provisos (Add#(_c, 8, n));
   function Bit#(n) pack(CustomBits#(n) c) = zeroExtend(c.x);
   function CustomBits#(n) unpack(Bit#(n) b) = CustomBits { x: truncate(b) };
endinstance

interface CoupledIfc#(numeric type n, numeric type m);
   method Bit#(m) dbl(Bit#(n) x);
   method Bit#(TAdd#(n, 4)) pktBits(Pkt#(n) p);
   method Bit#(32) pktSize;
endinterface

(* synthesize *)
module mkCoupled(CoupledIfc#(n, m))
   provisos (Add#(n, n, m));
   method Bit#(m) dbl(Bit#(n) x) = { x, x };
   method Bit#(TAdd#(n, 4)) pktBits(Pkt#(n) p) = pack(p);
   method Bit#(32) pktSize = fromInteger(valueOf(SizeOf#(Pkt#(n))));
endmodule

interface SubRetIfc#(numeric type m);
   method Bit#(m) get;
endinterface

(* synthesize *)
module mkSubRet#(Bit#(w) x)(SubRetIfc#(TSub#(w, 1)))
   provisos (Add#(2, _k, w));
   method get = truncate(x);
endmodule

interface CustomIfc;
   method Bit#(8) get;
endinterface

(* synthesize *)
module mkCustomBitsMod#(CustomBits#(n) arg)(CustomIfc)
   provisos (Add#(8, _k, n));
   method get = arg.x;
endmodule

interface OrderIfc#(numeric type zeta_w, numeric type alpha_w);
   method Bit#(zeta_w) getZ;
   method Bit#(alpha_w) getA;
endinterface

(* synthesize *)
module mkNormOrder#(Bit#(zeta_w) z, Bit#(alpha_w) a)(OrderIfc#(zeta_w, alpha_w))
   provisos (Add#(alpha_w, 0, alpha_alias), Add#(1, _a, alpha_alias));
   method getZ = z;
   method getA = a;
endmodule

interface FlatPair#(numeric type x, numeric type y);
   method Bit#(x) gx;
   method Bit#(y) gy;
endinterface

(* synthesize *)
module mkFlat1#(Bit#(a) x, Bit#(b1) y)(FlatPair#(a, b1));
   method gx = x;
   method gy = y;
endmodule

(* synthesize *)
module mkFlat2#(Bit#(ab) x)(FlatPair#(ab, 1));
   method gx = x;
   method gy = 1;
endmodule

// Specialization naming regression: template mkPairT at (12, 3) and template
// mkPairT_s_12_3 at (4) produce distinct Bluesim specializations mkPairT_s_12_3
// and mkPairT_s_12_3_s_4 and must NOT raise a false G0145 clash.
interface PairTIfc#(numeric type a, numeric type b);
   method Bit#(TAdd#(a, b)) sumBits(Bit#(a) x, Bit#(b) y);
endinterface
interface LeafTIfc#(numeric type w);
   method Bit#(w) idBits(Bit#(w) x);
endinterface

(* synthesize *)
module mkPairT(PairTIfc#(a, b));
   method Bit#(TAdd#(a, b)) sumBits(Bit#(a) x, Bit#(b) y) = { x, y };
endmodule

(* synthesize *)
module mkPairT_s_12_3(LeafTIfc#(w));
   method Bit#(w) idBits(Bit#(w) x) = x;
endmodule

// 12. Tagged union with two symbolic-width members (flattened VEUnknownSym "A").
typedef union tagged {
   Bit#(a) First;
   Bit#(b) Second;
} Either2#(numeric type a, numeric type b) deriving (Bits);

interface Either2Ifc#(numeric type a, numeric type b);
   method Either2#(a, b) mkFirst(Bit#(a) x);
   method Either2#(a, b) mkSecond(Bit#(b) y);
endinterface

(* synthesize *)
module mkEither2(Either2Ifc#(a, b))
   provisos (Add#(1, _a, a), Add#(1, _b, b));
   method mkFirst(x)  = tagged First x;
   method mkSecond(y) = tagged Second y;
endmodule

// 13. Clamped width TMin#(TMax#(w, 8), 8) on inlined Reg, CReg, and RWire.
interface ClampStateIfc#(numeric type w);
   method Action write(Bit#(TMin#(TMax#(w, 8), 8)) v);
   method Bit#(TMin#(TMax#(w, 8), 8)) read;
endinterface

(* synthesize *)
module mkClampState(ClampStateIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(TMin#(TMax#(w, 8), 8))) r <- mkReg(0);
   Reg#(Bit#(TMin#(TMax#(w, 8), 8))) cr[2] <- mkCReg(2, 0);
   RWire#(Bit#(TMin#(TMax#(w, 8), 8))) rw <- mkRWire;
   method Action write(Bit#(TMin#(TMax#(w, 8), 8)) v);
      r <= v;
      cr[0] <= v ^ 'h0F;
      rw.wset(v);
   endmethod
   method read = r ^ cr[1] ^ fromMaybe(0, rw.wget);
endmodule

// 14. Size parameter named `r` (must not collide with class Generic a r).
interface VarRIfc#(numeric type w);
   method Bit#(w) get;
   method Action set(Bit#(w) x);
endinterface

(* synthesize *)
module mkVarR(VarRIfc#(r))
   provisos (Add#(1, _r, r));
   Reg#(Bit#(r)) q <- mkReg(0);
   method get = q;
   method Action set(Bit#(r) x); q <= x; endmethod
endmodule

// 15. Signed Int#(w) / 3 and (en_r && wide) || frc_r rule guard in Bluesim.
interface SignedDivGateIfc#(numeric type w);
   method Int#(w) div3(Int#(w) x);
   method Bit#(w) cnt;
endinterface

(* synthesize *)
module mkSignedDivGate(SignedDivGateIfc#(w))
   provisos (Add#(3, _w, w));
   Reg#(Bit#(w)) c <- mkReg(0);
   Reg#(Bool) en_r <- mkReg(False);
   Reg#(Bool) frc_r <- mkReg(False);
   Bit#(32) wv = fromInteger(valueOf(w));
   Bool wide = wv > 16;
   rule tick ((en_r && wide) || frc_r);
      c <= c + 1;
   endrule
   method Int#(w) div3(Int#(w) x) = x / 3;
   method cnt = c;
endmodule

// 16. Signed constant arithmetic shift right by >= instantiated width.
interface SraConstIfc#(numeric type w);
   method Bit#(w) sraConst;
   method Bit#(w) sraDyn(Bit#(w) x);
endinterface

(* synthesize *)
module mkSraConst(SraConstIfc#(w))
   provisos (Add#(1, _w, w));
   Int#(w) m = unpack('1);
   method Bit#(w) sraConst = pack(m >> 4);
   method Bit#(w) sraDyn(Bit#(w) x);
      Int#(w) sx = unpack(x);
      return pack(sx >> 4);
   endmethod
endmodule

// 17. Ordinary Integer value parameter truncated into a concatenation.
interface IntCatIfc;
   method Bit#(8) catLo(Bit#(4) a);
endinterface

(* synthesize *)
module mkIntParamCat#(parameter Integer val)(IntCatIfc);
   Bit#(4) v = fromInteger(val);
   method Bit#(8) catLo(Bit#(4) a) = {a, v};
endmodule

// 17b. Concrete module with parameter Integer concatenated in a register reset value.
(* synthesize *)
module mkIntParamRegCat#(parameter Integer n)(Reg#(Bit#(8)));
   Reg#(Bit#(8)) r <- mkReg({fromInteger(n), 4'd3});
   return r;
endmodule

// 18. Polymorphic function with SizeOf#(Bit#(TMul#(2, n))) (CtxRed regression).
function Bit#(1) topBitMul2(Bit#(TMul#(2, n)) x)
   provisos (Add#(1, k, SizeOf#(Bit#(TMul#(2, n)))));
   return truncateLSB(x);
endfunction

(* synthesize *)
module sysReviewRegressionsBSV(Empty);
   MemIfc#(12) m12 <- mkSymMem;
   MemIfc#(70) m70 <- mkSymMem;
   BitOpsIfc#(10, 4) bo10 <- mkSymBitOps(10'h2A5, 100'hA_BCDE_1234_5678_9ABC_DEF0_1234);
   BitOpsIfc#(70, 6) bo70 <- mkSymBitOps(70'h35_1122_3344_5566_7788, 100'h1_0000_0000_0000_0000_0000_0005);
   SatEdgeIfc#(1) s1 <- mkSatEdge;
   SatEdgeIfc#(8) s8 <- mkSatEdge;
   CoupledIfc#(6, 12) cp <- mkCoupled;
   SubRetIfc#(5) sr <- mkSubRet(6'h2D);
   CustomBits#(12) c12 = CustomBits { x: 8'h5A };
   CustomIfc cb <- mkCustomBitsMod(c12);
   OrderIfc#(5, 3) ord <- mkNormOrder(5'h13, 3'h6);
   FlatPair#(4, 2) fp1 <- mkFlat1(4'h9, 2'h2);
   FlatPair#(6, 1) fp2 <- mkFlat2(6'h2A);
   PairTIfc#(12, 3) pt <- mkPairT;
   LeafTIfc#(4) lt <- mkPairT_s_12_3;
   Either2Ifc#(8, 4) e84 <- mkEither2;
   Either2Ifc#(3, 7) e37 <- mkEither2;
   Either2Ifc#(5, 5) e55 <- mkEither2;
   ClampStateIfc#(4) cs4 <- mkClampState;
   VarRIfc#(6) vr6 <- mkVarR;
   SignedDivGateIfc#(8) sd8 <- mkSignedDivGate;
   SraConstIfc#(3) sra3 <- mkSraConst;
   SraConstIfc#(4) sra4 <- mkSraConst;
   SraConstIfc#(8) sra8 <- mkSraConst;
   IntCatIfc ipc <- mkIntParamCat(15);
   Reg#(Bit#(8)) ipr5 <- mkIntParamRegCat(5);
   Reg#(Bit#(8)) ipr12 <- mkIntParamRegCat(12);

   Reg#(Bit#(3)) step <- mkReg(0);

   rule r0 (step == 0);
      m12.wrRF(2'd1, 12'hABC);
      m70.wrRF(2'd2, 70'h15_FEDC_BA98_7654_3210);
      m12.reqBram(True, 3'd3, 12'h456);
      m70.reqBram(True, 3'd4, 70'h2A_0123_4567_89AB_CDEF);
      s1.setX(1'b1);
      s8.setX(8'd1);
      cs4.write(8'hA3);
      vr6.set(6'h2B);
      step <= 1;
   endrule

   rule r1 (step == 1);
      m12.reqBram(False, 3'd3, 0);
      m70.reqBram(False, 3'd4, 0);
      step <= 2;
   endrule

   rule r2 (step == 2);
      Vector#(4, Bit#(10)) v10 = cons(10'h1, cons(10'h2, cons(10'h3, cons(10'h4, nil))));
      let rv10 = bo10.revVec(v10);
      $display("mem rf=%03h,%018h bram=%03h,%018h",
               m12.rdRF(2'd1), m70.rdRF(2'd2), m12.respBram, m70.respBram);
      $display("bo10 p=%03h de=%02h sc=%02h,%02h ops=%b zx=%03h sx=%03h nn1=%03h le=%h inv=%b rv=%03h,%03h",
               bo10.getParam, bo10.dynExt(10'h3A5, 10'd2),
               bo10.symCase(10'd5), bo70.symCase(70'd9),
               bo10.bitOps(10'h201),
               bo10.zExt(10'h201), bo10.sExt(10'h201),
               bo10.negNot1, bo10.logExpExt(4'hB), isValid(bo10.mkInv),
               rv10[0], rv10[3]);
      $display("bo70 p=%018h wp=%025h de=%02h ops=%b nn1=%018h",
               bo70.getParam, bo70.getWideParam,
               bo70.dynExt(70'h2A_FEDC_BA98_7654_3210, 70'd60),
               bo70.bitOps(70'h20_0000_0000_0000_0000),
               bo70.negNot1);
      $display("sat tag=%02h,%02h z1=%b,%b",
               s1.getTag, s8.getTag,
               s1.eqZeroAndAllOnes(1'b0), s8.eqZeroAndAllOnes(8'hFF));
      $display("erg cp=%03h,%03h,%0d sr=%02h cb=%02h ord=%02h,%h fp=%h,%h,%02h,%h pt=%04h,%h",
               cp.dbl(6'h15), cp.pktBits(Pkt { payload: 6'h2B, hdr: 4'hC }), cp.pktSize,
               sr.get, cb.get, ord.getZ, ord.getA,
               fp1.gx, fp1.gy, fp2.gx, fp2.gy,
               pt.sumBits(12'h345, 3'h5), lt.idBits(4'hD));
      step <= 3;
   endrule

   rule r3 (step == 3);
      $display("sat2 z1=%b,%b",
               s1.eqZeroAndAllOnes(1'b1), s8.eqZeroAndAllOnes(8'd0));
      $display("late e=%b,%b,%b,%b,%b,%b cs=%02h vr=%02h sd0=%0d,cnt=%0d sra=%b,%b,%b,%b ipc=%02h,%02h,%02h tb=%b",
               pack(e84.mkFirst(8'hA5)), pack(e84.mkSecond(4'hD)),
               pack(e37.mkFirst(3'h5)), pack(e37.mkSecond(7'h5A)),
               pack(e55.mkFirst(5'h15)), pack(e55.mkSecond(5'h0E)),
               cs4.read, vr6.get,
               sd8.div3(-41), sd8.cnt,
               sra3.sraConst, sra4.sraConst, sra8.sraConst, sra3.sraDyn(3'b111),
               ipc.catLo(4'd1), ipr5, ipr12, topBitMul2(6'h29));
      step <= 4;
   endrule

   rule r4 (step == 4);
      $display("sd1=%0d,%0d ops2=%b,%b", sd8.div3(0), sd8.cnt, bo10.bitOps(10'h200), bo70.bitOps(70'h1));
      step <= 5;
   endrule

   rule r5 (step == 5);
      $display("sd2=%0d,%0d ops3=%b", sd8.div3(41), sd8.cnt, bo10.bitOps(10'h001));
      step <= 6;
   endrule

   rule r6 (step == 6);
      $display("sd3=%0d,%0d", sd8.div3(82), sd8.cnt);
      $finish(0);
   endrule
endmodule
