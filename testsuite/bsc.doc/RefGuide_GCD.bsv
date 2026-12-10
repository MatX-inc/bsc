// Example from BSV Reference Guide, "Synthesizing Modules -> Type Polymorphism"

interface ArithIO#(type a);
   method Action start(a x, a y);
   method a      result;
endinterface: ArithIO

(* synthesize *)
module mkGCD(ArithIO#(Bit#(size_t)))
   provisos (Add#(1, _s, size_t));

   Reg#(Bit#(size_t)) x();
   mkRegU reg_1(x);

   Reg#(Bit#(size_t)) y();
   mkRegU reg_2(y);

   rule flip (x > y && y != 0);
      x <= y;
      y <= x;
   endrule

   rule sub (x <= y && y != 0);
      y <= y - x;
   endrule

   method Action start(Bit#(size_t) num1, Bit#(size_t) num2) if (y == 0);
      action
         x <= num1;
         y <= num2;
      endaction
   endmethod: start

   method Bit#(size_t) result() if (y == 0);
      result = x;
   endmethod: result
endmodule: mkGCD
