package Bodies;

// Two methods on the same register. The client can issue at most one
// request per cycle. Their order in the generated file is discovered.
interface Meter;
    method ActionValue#(Bit#(8)) add(Bit#(8) x);
    method ActionValue#(Bit#(8)) peek;
endinterface

(* synthesize *)
module mkMeter(Meter);
    Reg#(Bit#(8)) count <- mkReg(0);

    method ActionValue#(Bit#(8)) add(Bit#(8) x);
        count <= count + x;
        return count;
    endmethod

    method ActionValue#(Bit#(8)) peek;
        return count;
    endmethod
endmodule

// Executable reference for a separately supplied immutable implementation.
interface Counter;
    method ActionValue#(Bit#(8)) step(Bit#(8) x);
endinterface

(* synthesize *)
module mkFixedBody(Counter);
    Reg#(Bit#(8)) count <- mkReg(7);

    method ActionValue#(Bit#(8)) step(Bit#(8) x);
        count <= (count ^ x) + 1;
        return count;
    endmethod
endmodule

endpackage
