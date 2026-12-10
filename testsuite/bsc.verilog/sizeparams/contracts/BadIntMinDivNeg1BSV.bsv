// Regression: joint INT_MIN / -1 overflow guard still rejects (INT_MIN, -1).

interface IntMinDivBadIfc#(numeric type a, numeric type b);
   method Int#(64) get();
endinterface

(* synthesize *)
module mkIntMinDivBad(IntMinDivBadIfc#(a, b));
   Integer num = valueOf(a) - 9223372036854775808;
   Integer den = valueOf(b) - 1;
   method Int#(64) get() = fromInteger(num / den);
endmodule

(* synthesize *)
module sysBadIntMinDivNeg1(Empty);
   IntMinDivBadIfc#(0, 0) dut <- mkIntMinDivBad;
   rule run;
      $display("%0d", dut.get());
      $finish(0);
   endrule
endmodule
