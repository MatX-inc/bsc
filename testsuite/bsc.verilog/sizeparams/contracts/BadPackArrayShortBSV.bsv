// Regression: packArray on a nonempty fixed array of Bit#(8) with unconstrained
// symbolic result width Bit#(w) must record w >= 8 and reject w = 4 with G0140.

import Array::*;

interface PackShortIfc#(numeric type w);
   method Bit#(w) get(Bit#(8) a, Bit#(8) b);
endinterface

(* synthesize *)
module mkPackShort(PackShortIfc#(w));
   method Bit#(w) get(Bit#(8) a, Bit#(8) b);
      Bit#(8) arr[2] = {a, b};
      return packArray(arr);
   endmethod
endmodule

(* synthesize *)
module sysBadPackShort4(Empty);
   PackShortIfc#(4) dut <- mkPackShort;
   rule run;
      $display("%h", dut.get(8'h12, 8'h34));
      $finish(0);
   endrule
endmodule
