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
