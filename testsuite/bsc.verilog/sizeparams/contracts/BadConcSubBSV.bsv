// Non-parameterized post-elaboration G0141 (says "Module", not "Size-parameterized module").
interface ConcBadIfc;
   method Bit#(1) get;
endinterface

(* synthesize *)
module mkConcBadSub(ConcBadIfc);
   Reg#(Bit#(TSub#(3, 4))) r <- mkReg(0);
   method get = 0;
endmodule
