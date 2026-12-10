// SAT abstraction and schedule-soundness tests for size-parameterized modules.

interface GCD#(numeric type w);
   method Action start(Bit#(w) a, Bit#(w) b);
   method Bit#(w) result();
endinterface

(* synthesize *)
module mkGCD(GCD#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) x <- mkReg(0);
   Reg#(Bit#(w)) y <- mkReg(0);

   rule swap (x > y && y != 0);
      x <= y;
      y <= x;
   endrule

   rule subtract (x <= y && y != 0);
      y <= y - x;
   endrule

   method Action start(Bit#(w) a, Bit#(w) b) if (y == 0);
      x <= a;
      y <= b;
   endmethod

   method Bit#(w) result() if (y == 0);
      return x;
   endmethod
endmodule

interface Timer#(numeric type w);
   method Action start(Bit#(w) n);
   method Bool done();
   method Bit#(w) cur();
endinterface

(* synthesize *)
module mkTimer(Timer#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) cnt <- mkReg(0);

   rule tick (cnt != 0);
      cnt <= cnt - 1;
   endrule

   method Action start(Bit#(w) n) if (cnt == 0);
      cnt <= n;
   endmethod

   method Bool done() = (cnt == 0);
   method Bit#(w) cur() = cnt;
endmodule

// Negative-literal soundness check: at w = 1, (-1 :: Bit#(1)) == (1 :: Bit#(1)),
// so rules guarded by (x == -1) and (x == 1) must NOT be falsely proved disjoint.
interface NegSound#(numeric type w);
   method Action load(Bit#(w) v);
   method Bit#(8) hits();
endinterface

(* synthesize *)
module mkNegSound(NegSound#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) x <- mkReg(0);
   Reg#(Bool) active <- mkReg(False);
   Reg#(Bit#(8)) acc <- mkReg(0);

   (* descending_urgency = "r_neg, r_one" *)
   rule r_neg (active && x == -1);
      acc <= acc + 8'h10;
      active <= False;
   endrule

   rule r_one (active && x == 1);
      acc <= acc + 8'h01;
      active <= False;
   endrule

   method Action load(Bit#(w) v) if (!active);
      x <= v;
      active <= True;
   endmethod

   method Bit#(8) hits() if (!active) = acc;
endmodule

(* synthesize *)
module sysSatGuardsBSV(Empty);
   GCD#(8) g8 <- mkGCD;
   GCD#(12) g12 <- mkGCD;
   Timer#(5) t5 <- mkTimer;
   NegSound#(1) ns1 <- mkNegSound;
   NegSound#(4) ns4 <- mkNegSound;
   Reg#(Bit#(4)) step <- mkReg(0);

   rule s0 (step == 0);
      g8.start(8'd48, 8'd18);
      g12.start(12'd1071, 12'd462);
      t5.start(5'd3);
      ns1.load(1'b1);
      ns4.load(4'd1);
      step <= 1;
   endrule

   rule s1 (step == 1 && t5.done);
      ns4.load(4'hF);
      step <= 2;
   endrule

   rule s2 (step == 2);
      $display("gcd8=%0d gcd12=%0d timer=%0d ns1=%02h ns4=%02h",
               g8.result, g12.result, t5.cur, ns1.hits, ns4.hits);
      $finish(0);
   endrule
endmodule
