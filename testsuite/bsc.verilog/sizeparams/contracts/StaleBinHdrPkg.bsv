// Helper package for testing stale .bo/.ba binary header rejection (S0005, 480.1).

package StaleBinHdrPkg;

interface StaleBinHdrIfc;
   method Bit#(8) val;
endinterface

(* synthesize *)
module mkStaleBinHdr(StaleBinHdrIfc);
   method Bit#(8) val = 8'h42;
endmodule

endpackage
