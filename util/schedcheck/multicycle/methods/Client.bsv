package Client;
import Bodies::*;

// Give schedcheck a synthesized child boundary for each real method
// interface. This probe is not used as the ready/enable wrapper.
interface Client;
    method Action visit(Bit#(8) amount);
endinterface

(* synthesize *)
module mkClient(Client);
    Meter meter <- mkMeter;
    Counter counter <- mkFixedBody;
    method Action visit(Bit#(8) amount);
        let x <- meter.add(amount);
        let y <- counter.step(amount);
    endmethod
endmodule

endpackage
