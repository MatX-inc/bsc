package Slots;
import Exchange::*;

// Route writes through two ordered, independently guarded positions.
module mkPositions#(Reg#(t) cellReg)(Array#(Reg#(t)))
  provisos (Bits#(t, n));
    RWire#(t) early <- mkRWire;
    RWire#(t) late <- mkRWire;
    (* fire_when_enabled, no_implicit_conditions *)
    rule commit;
        if (late.wget matches tagged Valid .x) cellReg <= x;
        else if (early.wget matches tagged Valid .y) cellReg <= y;
    endrule
    Reg#(t) ports[2];
    ports[0] = interface Reg;
        method _read = cellReg;
        method _write = early.wset;
    endinterface;
    ports[1] = interface Reg;
        method _read = fromMaybe(cellReg, early.wget);
        method _write = late.wset;
    endinterface;
    return ports;
endmodule

// One set of method bodies. An elaboration-time value chooses forwarding
// direction and eligibility. Storage layout is a separate provider choice.
module mkSlot#(Integer age, Bool split)(Slot#(t))
  provisos (Bits#(t, n));
    if (age < 0 || age > 3)
        errorM("Expected FIFO age between zero and three");
    Integer put = (age == 0) ? 0 : 1;
    Integer get = 1 - put;
    Reg#(Maybe#(t)) slots[2];
    if (split) begin
        Reg#(Bool) validCell <- mkReg(False);
        Reg#(Bool) valid[2] <- mkPositions(validCell);
        Reg#(t) dataCell <- mkRegU;
        Reg#(t) data[2] <- mkPositions(dataCell);
        for (Integer i = 0; i < 2; i = i+1)
            slots[i] = interface Reg;
                method _read = valid[i] ? tagged Valid data[i] : tagged Invalid;
                method Action _write(Maybe#(t) v);
                    valid[i] <= isValid(v);
                    if (v matches tagged Valid .x) data[i] <= x;
                endmethod
            endinterface;
    end
    else begin
        Reg#(Maybe#(t)) packedCell <- mkReg(tagged Invalid);
        Reg#(Maybe#(t)) packedSlots[2] <- mkPositions(packedCell);
        slots = packedSlots;
    end

    // A dequeue-first slot already imposes a gap of one. Charge only
    // the remaining clocks after a successful enqueue, even during idle.
    Bool eligible = True;
    PulseWire filled <- mkPulseWire;
    if (age > 1) begin
        Reg#(UInt#(2)) pending <- mkReg(0);
        (* fire_when_enabled, no_implicit_conditions *)
        rule advance;
            if (filled) pending <= fromInteger(age - 1);
            else if (pending != 0) pending <= pending - 1;
        endrule
        eligible = pending == 0;
    end
    method Action enq(t x) if (!isValid(slots[put]) && eligible);
        slots[put] <= tagged Valid x;
        filled.send;
    endmethod
    method ActionValue#(t) deq if (isValid(slots[get]) && eligible);
        slots[get] <= tagged Invalid;
        return fromMaybe(?, slots[get]);
    endmethod
endmodule

// An alternate boundary for schedcheck. Use ordinary value inputs and inline
// the selected providers so the checker sees all of the wire dependencies.
interface Results#(type t);
    (* always_ready *) method Bool accepted;
    (* always_ready *) method Bool firedAB;
    (* always_ready *) method Bool firedBA;
    (* always_ready *) method t valueAB;
    (* always_ready *) method t valueBA;
    (* always_ready *) method Bool primed;
endinterface

module mkInline#(Bool driveOffer, t driveAmount, Integer ageA, Integer ageB,
                 Bool split, Bool seedA, t seed, Integer latency)(Results#(t))
  provisos (Bits#(t, n), Arith#(t), Bitwise#(t));
    Slot#(t) a <- mkSlot(ageA, split);
    Slot#(t) b <- mkSlot(ageB, split);
    let result <- mkExchange(a, b, seedA, seed, latency);
    (* fire_when_enabled, no_implicit_conditions *)
    rule offer;
        result.drive(driveOffer, driveAmount);
    endrule
    method accepted = result.accepted;
    method firedAB = result.firedAB;
    method firedBA = result.firedBA;
    method valueAB = result.valueAB;
    method valueBA = result.valueBA;
    method primed = result.primed;
endmodule
endpackage
