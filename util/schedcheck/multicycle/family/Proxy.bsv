package Proxy;
import Exchange::*;

// Discovery only. Both method calls must remain visible to Bluetcl.
// No hardware or service guarantee is inferred from this placeholder.
import "BVI" OpenSlot = module mkOpenSlot(Slot#(t))
    provisos (Bits#(t, n));
    parameter WIDTH = valueOf(n);
    default_clock clk(CLK);
    default_reset rst(RST_N);
    method enq(IN) enable(EN_enq) ready(RDY_enq);
    method OUT deq() enable(EN_deq) ready(RDY_deq);
    schedule enq C enq;
    schedule deq C deq;
    schedule enq CF deq;
endmodule
endpackage
