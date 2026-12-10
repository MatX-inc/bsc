// Example from BSC User Guide, "Interfaces and Ports"

interface Pair #(numeric type a_w, numeric type b_w);
   method Action put(Bit#(a_w) a, Bit#(b_w) b);
   method Bit#(TAdd#(a_w, b_w)) both;
endinterface

(* synthesize *)
module mkPair (Pair#(a_w, b_w))
   provisos (Add#(1, _a, a_w), Add#(1, _b, b_w));
   Reg#(Bit#(a_w)) ra <- mkReg(0);
   Reg#(Bit#(b_w)) rb <- mkReg(0);
   method Action put(Bit#(a_w) a, Bit#(b_w) b);
      ra <= a;
      rb <= b;
   endmethod
   method Bit#(TAdd#(a_w, b_w)) both = {ra, rb};
endmodule
