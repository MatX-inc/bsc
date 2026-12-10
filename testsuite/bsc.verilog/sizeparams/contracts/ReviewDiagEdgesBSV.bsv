// Diagnostic edge-case regressions (each tested individually with -g).
import Vector::*;

// 1. Phantom numeric parameter on struct argument -> T0043.
typedef struct { Bit#(8) x; } PhantomFoo#(numeric type n) deriving (Bits, Eq);
interface Ifc8;
   method Bit#(8) get;
endinterface

module mkBadPhantomArg#(PhantomFoo#(n) arg)(Ifc8);
   method get = arg.x;
endmodule

// 2. Symbolic-length Vector of subinterfaces -> T0043.
interface SubIfc;
   method Bit#(8) v;
endinterface
interface SymVecSubIfc#(numeric type n);
   interface Vector#(n, SubIfc) subs;
endinterface

module mkBadSymVecIfc(SymVecSubIfc#(n));
   interface subs = replicate(interface SubIfc; method v = 5; endinterface);
endmodule

// 3. Unreduced Bits proviso on size-parameterized module -> T0043 naming proviso.
typedef struct { Bit#(w) x; } RawReq#(numeric type w);
interface WIfc#(numeric type w);
   method Bit#(w) get;
endinterface

module mkBadBitsProviso#(Bit#(w) x)(WIfc#(w))
   provisos (Bits#(RawReq#(w), sz));
   method get = x;
endmodule

// 4. Negative literal on symbolic UInt#(w) -> T0051 naming UInt#(w).
interface UIntIfc#(numeric type w);
   method UInt#(w) get;
endinterface

module mkBadNegUInt(UIntIfc#(w));
   method UInt#(w) get = fromInteger(-1);
endmodule

// 5. Static compile-time messageM conditioned on valueOf(w) -> G0142.
module mkBadSymMsg(WIfc#(w))
   provisos (Add#(1, _w, w));
   messageM((valueOf(w) > 8) ? "wide" : "narrow");
   method Bit#(w) get = 0;
endmodule

// 6. Dynamic messageM on symbolic Reg -> G0013 (NOT G0142).
module mkBadDynMsg(WIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(w)) r <- mkReg(0);
   messageM(r == 0 ? "zero" : "nonzero");
   method get = r;
endmodule
