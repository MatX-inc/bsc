// Importer of StaleBinHdrPkg to exercise stale .bo/.ba rejection (S0005, 480.1).

package StaleBinHdrUse;

import StaleBinHdrPkg::*;

(* synthesize *)
module sysStaleBinHdrUse(Empty);
   StaleBinHdrIfc dut <- mkStaleBinHdr;
   rule r;
      $display("%02h", dut.val);
      $finish(0);
   endrule
endmodule

endpackage
