// Example from BSV Reference Guide, "Synthesizing Modules -> Type Polymorphism"

interface ArithIO #(type a_type);
   method Action start(a_type num1, a_type num2);
   method a_type result();
endinterface: ArithIO

(* synthesize *)
module mkGCD (ArithIO#(Bit#(size_t)));
   Reg#(Bit#(size_t)) x <- mkRegU;
   Reg#(Bit#(size_t)) y <- mkReg(0);

   rule subtract (x > y && y != 0);
      x <= x - y;
   endrule

   rule swap (x <= y && y != 0);
      x <= y;
      y <= x;
   endrule

   method Action start(Bit#(size_t) num1, Bit#(size_t) num2) if (y == 0);
      x <= num1;
      y <= num2;
   endmethod

   method Bit#(size_t) result() if (y == 0);
      return x;
   endmethod
endmodule
