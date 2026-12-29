package Exchange;

// The two callers see the same interface for every age and representation.
interface Slot#(type t);
    method Action enq(t x);
    method ActionValue#(t) deq;
endinterface

// The atomic view and both physical transfers use the same payload functions.
function t toA(t x) provisos (Bitwise#(t));
    return ~x;
endfunction

function t toB(t x, t amount) provisos (Arith#(t));
    return x + amount;
endfunction

// A complete, separately synthesized method. The initial token is its
// reset state. The linked implementation primes its slots before use.
interface ExchangeMethod#(type t);
    method ActionValue#(Tuple2#(t, t)) exchange(t amount);
endinterface

module mkExchangeMethod#(Bool seedA, t seed)(ExchangeMethod#(t))
  provisos (Bits#(t, n), Arith#(t), Bitwise#(t));
    Reg#(t) token <- mkReg(seed);
    method ActionValue#(Tuple2#(t, t)) exchange(t amount);
        t x = seedA ? token : toA(token);
        t y = seedA ? toB(token, amount) : token;
        token <= seedA ? toA(y) : toB(x, amount);
        return tuple2(x, y);
    endmethod
endmodule

// drive supplies an offer each clock. Only accepted commits a pair.
// The two observations are returned zero or one clock after that pulse.
interface Exchange#(type t);
    (* always_ready, always_enabled *)
    method Action drive(Bool offer, t amount);
    (* always_ready *) method Bool accepted;
    (* always_ready *) method Bool firedAB;
    (* always_ready *) method Bool firedBA;
    (* always_ready *) method t valueAB;
    (* always_ready *) method t valueBA;
    (* always_ready *) method Bool primed;
endinterface

module mkExchange#(Slot#(t) a, Slot#(t) b, Bool seedA, t seed, Integer latency)(Exchange#(t))
  provisos (Bits#(t, n), Arith#(t), Bitwise#(t));
    if (latency != 0 && latency != 1)
        errorM("Expected response latency zero or one");
    Reg#(Bool) live <- mkReg(False);
    Wire#(Bool) offered <- mkDWire(False);
    Wire#(t) delta <- mkDWire(0);
    Wire#(Maybe#(t)) outAB <- mkDWire(tagged Invalid);
    Wire#(Maybe#(t)) outBA <- mkDWire(tagged Invalid);

    ReadOnly#(Maybe#(t)) seenAB = regToReadOnly(outAB);
    ReadOnly#(Maybe#(t)) seenBA = regToReadOnly(outBA);
    if (latency == 1) begin
        Reg#(Maybe#(t)) delayedAB <- mkReg(tagged Invalid);
        Reg#(Maybe#(t)) delayedBA <- mkReg(tagged Invalid);
        (* fire_when_enabled, no_implicit_conditions *)
        rule capture;
            delayedAB <= outAB;
            delayedBA <= outBA;
        endrule
        seenAB = regToReadOnly(delayedAB);
        seenBA = regToReadOnly(delayedBA);
    end

    // Both slots start empty. An ordinary value determines which one
    // receives the first token. Neither transfer can fire on this clock.
    (* fire_when_enabled *)
    rule prime (!live);
        if (seedA) a.enq(seed);
        else b.enq(seed);
        live <= True;
    endrule

    (* fire_when_enabled *)
    rule ab (live && offered);
        let x <- a.deq;
        b.enq(toB(x, delta));
        outAB <= tagged Valid x;
    endrule

    (* fire_when_enabled *)
    rule ba (live && offered);
        let x <- b.deq;
        a.enq(toA(x));
        outBA <= tagged Valid x;
    endrule

    method Action drive(Bool offer, t amount);
        offered <= offer;
        delta <= amount;
    endmethod
    method accepted = isValid(outAB) && isValid(outBA);
    method firedAB = isValid(seenAB);
    method firedBA = isValid(seenBA);
    method valueAB = fromMaybe(0, seenAB);
    method valueBA = fromMaybe(0, seenBA);
    method primed = live;
endmodule
endpackage
