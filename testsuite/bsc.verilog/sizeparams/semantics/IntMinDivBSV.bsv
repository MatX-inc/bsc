// Regression: signed division where divisor may be -1 must preserve valid
// specializations such as INT_MIN / 2 and (INT_MIN + 1) / -1 while still
// guarding against INT_MIN / -1 overflow.

interface IntMinDivIfc#(numeric type a, numeric type b);
   method Int#(64) get();
endinterface

(* synthesize *)
module mkIntMinDiv(IntMinDivIfc#(a, b));
   Integer num = valueOf(a) - 9223372036854775808;
   Integer den = valueOf(b) - 1;
   method Int#(64) get() = fromInteger(num / den);
endmodule

(* synthesize *)
module sysIntMinDivBSV(Empty);
   // INT_MIN / 2 = -4611686018427387904
   IntMinDivIfc#(0, 3) dut1 <- mkIntMinDiv;
   // (INT_MIN + 1) / -1 = 9223372036854775807
   IntMinDivIfc#(1, 0) dut2 <- mkIntMinDiv;
   rule run;
      $display("q1=%0d q2=%0d", dut1.get(), dut2.get());
      $finish(0);
   endrule
endmodule
