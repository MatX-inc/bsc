// Regression for parameter-indexed PrimCase / PrimArrayDynSelect in both
// combinational wire context (avoiding permanent 'bx from always @(w)) and
// register init Param context (-no-inline-reg).

import Vector::*;

interface RomIfc#(numeric type w);
   method Bit#(8) getWire;
   method Bit#(8) getReg;
   method Bit#(w) _keep;
endinterface

(* synthesize *)
module mkParamRom(RomIfc#(w)) provisos (Add#(1, _k, w));
   Vector#(4, Bit#(8)) rom = cons(8'h11, cons(8'h22, cons(8'h33, cons(8'h44, nil))));
   Bit#(2) idx = fromInteger(valueOf(w));
   Reg#(Bit#(8)) r <- mkReg(rom[idx]);
   method Bit#(8) getWire = rom[idx];
   method Bit#(8) getReg  = r;
   method Bit#(w) _keep   = 0;
endmodule

(* synthesize *)
module sysParamRomBSV(Empty);
   RomIfc#(1) d1 <- mkParamRom;
   RomIfc#(2) d2 <- mkParamRom;
   rule r;
      $display("d1=%02h/%02h d2=%02h/%02h", d1.getWire, d1.getReg, d2.getWire, d2.getReg);
      $finish(0);
   endrule
endmodule
