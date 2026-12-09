package ZeroConstParamBSV;

import "BDPI" function Bit#(8) zfn_zero_arg(Bit#(0) z, Bit#(8) x);

interface Ifc8;
   method Bit#(8) get(Bit#(8) x);
endinterface

(* synthesize *)
module mkLeafZeroParam#(parameter Bit#(0) p)(Ifc8);
   method Bit#(8) get(Bit#(8) x) = (p == 0) ? zfn_zero_arg(0, x) : ~x;
endmodule

endpackage
