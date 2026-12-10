// Contract tests for symbolic Integer div/mod/quot/rem:
//   - Divisor becoming 0 at instantiation (w - 4 /= 0 at w = 4) -> G0140
//   - Remainder out of Bit#(4) target range (w % 100 <= 15 at w = 50) -> G0140
//   - log2(w % 4) non-positive domain violation (w % 4 >= 1 at w = 8) -> G0140

interface LeafIfc#(numeric type w);
   method Bit#(16) val;
endinterface

(* synthesize *)
module mkDivShift(LeafIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(16) val = fromInteger(quot(100, valueOf(w) - 4));
endmodule

(* synthesize *)
module mkModNarrow(LeafIfc#(w))
   provisos (Add#(1, _w, w));
   Bit#(4) narrowVal = fromInteger(valueOf(w) % 100);
   method Bit#(16) val = zeroExtend(narrowVal);
endmodule

(* synthesize *)
module mkDivShiftOne(LeafIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(16) val = fromInteger(quot(100, valueOf(w) - 1));
endmodule

(* synthesize *)
module mkLogMod(LeafIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(16) val = fromInteger(log2(valueOf(w) % 4));
endmodule

module sysBadDivZero(Empty);
   LeafIfc#(4) bad <- mkDivShift;
   rule r;
      $display("%0d", bad.val);
      $finish(0);
   endrule
endmodule

module sysBadModNarrow(Empty);
   LeafIfc#(50) bad <- mkModNarrow;
   rule r;
      $display("%0d", bad.val);
      $finish(0);
   endrule
endmodule

module sysBadLogMod(Empty);
   LeafIfc#(8) bad <- mkLogMod;
   rule r;
      $display("%0d", bad.val);
      $finish(0);
   endrule
endmodule

// 477.1: mod(12, valueOf(w)) as divisor of quot must fail G0140 at w = 3.
(* synthesize *)
module mkQuotMod12(LeafIfc#(w));
   method Bit#(16) val = fromInteger(quot(100, mod(12, valueOf(w))));
endmodule

module sysBadQuotMod12(Empty);
   LeafIfc#(3) bad <- mkQuotMod12;
   rule r;
      $display("%0d", bad.val);
      $finish(0);
   endrule
endmodule

// 477.3: Integer index valueOf(w)/2 on Bit#(8) must fail G0140 at w = 16.
interface BitSel8Ifc#(numeric type w);
   method Bit#(1) sel(Bit#(8) x);
endinterface

(* synthesize *)
module mkDivBitSel8(BitSel8Ifc#(w));
   method Bit#(1) sel(Bit#(8) x) = x[valueOf(w) / 2];
endmodule

module sysBadDivBitSel8(Empty);
   BitSel8Ifc#(16) bad <- mkDivBitSel8;
   rule r;
      $display("%b", bad.sel(8'hAA));
      $finish(0);
   endrule
endmodule

// 477.5: Signed 64-bit INT_MIN / -1 overflow must fail G0140 at w = 5.
interface MinDivIfc#(numeric type w);
   method Int#(64) q;
endinterface

(* synthesize *)
module mkMinDivNeg1(MinDivIfc#(w));
   method Int#(64) q = fromInteger(quot(valueOf(w) - 9223372036854775813, -1));
endmodule

module sysBadMinDivNeg1(Empty);
   MinDivIfc#(5) bad <- mkMinDivNeg1;
   rule r;
      $display("%0d", bad.q);
      $finish(0);
   endrule
endmodule

// 477.11: Static-only Rules and Clock conditional on valueOf(w) -> G0142.
interface PlainWIfc#(numeric type w);
   method Bit#(w) get;
endinterface

module mkBadSymRules(PlainWIfc#(w)) provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) rg <- mkReg(0);
   Rules r1 = rules rule a; rg <= rg + 1; endrule endrules;
   Rules r2 = rules rule b; rg <= rg + 2; endrule endrules;
   Rules chosen = (valueOf(w) > 8) ? r1 : r2;
   addRules(chosen);
   method get = rg;
endmodule

module mkBadSymClock#(Clock clk2)(PlainWIfc#(w)) provisos (Add#(1, _w, w));
   Clock c1 <- exposeCurrentClock;
   Clock chosen = (valueOf(w) > 8) ? c1 : clk2;
   Reg#(Bit#(w)) rg <- mkReg(0, clocked_by chosen);
   method get = rg;
endmodule
