package MixBSVParent;

import MixClassicChild::*;

interface MixParentIfc#(numeric type n);
   method Bit#(TLog#(n)) idx(Bit#(TLog#(n)) x);
   method Bit#(8) getN;
endinterface

(* synthesize *)
module mkMixBSVParent(MixParentIfc#(n)) provisos (Add#(2, _k, n));
   MixChildIfc#(n) child <- mkMixClassicChild;
   method idx = child.idx;
   method getN = child.getN;
endmodule

endpackage
