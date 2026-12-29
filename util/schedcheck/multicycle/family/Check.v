// Two-state synchronous proof harnesses. The driver exposes proof witnesses
// on a copy of the elaborated RTL. No debug ports are added to the design.
`ifdef CHILD
module Check(input CLK, RST_N, offerPut, offerTake, input [`W-1:0] value, output ok);
   wire canPut, canTake, readyPut, readyTake;
   wire put = offerPut && canPut;
   wire take = offerTake && canTake;
   wire [`W-1:0] result, actual;
   wire [`W:0] expected, state;
   wire [1:0] left, waitA;
   SlotLaw #(.AGE(`AGE)) spec(CLK, RST_N, value, put, take,
                              canPut, canTake, result, expected, left);
   `CHILD dut(.CLK(CLK), .RST_N(RST_N), .enq_x(value), .EN_enq(put), .EN_deq(take),
              .RDY_enq(readyPut), .RDY_deq(readyTake), .deq(actual),
`ifdef DELAY_A
              .tapWaitA(waitA),
`endif
`ifdef SPLIT
              .tapFullA(state[`W]), .tapDataA(state[`W-1:0])
`else
              .tapStateA(state)
`endif
              );
`ifndef DELAY_A
   assign waitA = 0;
`endif
   assign ok = (state[`W] == expected[`W]) && (!expected[`W] || state == expected) &&
               (left == waitA) && (!left || expected[`W]) &&
               (canPut == readyPut) && (canTake == readyTake) && (!canTake || result == actual);
endmodule
`else
module Check(input CLK, RST_N, offer, input [`W-1:0] amount, output ok);
   wire accepted, firedAB, firedBA, primed;
   wire [`W-1:0] valueAB, valueBA;
   wire [`W:0] stateA, stateB;
   wire [1:0] waitA, waitB;
   wire putA, putB, takeA, takeB, canPutA, canPutB, canTakeA, canTakeB;
   wire [`W-1:0] inA, inB;
`ifdef INLINE
   wire prime, abFire, baFire;
   mkFlat dut(.tap_prime(prime), .tap_ab(abFire), .tap_ba(baFire),
`else
   mkTop dut(.tapPutA(putA), .tapTakeA(takeA), .tapPutB(putB), .tapTakeB(takeB),
             .tapCanPutA(canPutA), .tapCanPutB(canPutB),
             .tapCanTakeA(canTakeA), .tapCanTakeB(canTakeB), .tapInA(inA), .tapInB(inB),
`endif
             .CLK(CLK), .RST_N(RST_N), .drive_offer(offer), .drive_amount(amount),
             .accepted(accepted), .primed(primed), .firedAB(firedAB), .firedBA(firedBA),
             .valueAB(valueAB), .valueBA(valueBA),
`ifdef DELAY_A
             .tapWaitA(waitA),
`endif
`ifdef DELAY_B
             .tapWaitB(waitB),
`endif
`ifdef SPLIT
             .tapFullA(stateA[`W]), .tapDataA(stateA[`W-1:0]),
             .tapFullB(stateB[`W]), .tapDataB(stateB[`W-1:0])
`else
             .tapStateA(stateA), .tapStateB(stateB)
`endif
             );
`ifndef DELAY_A
   assign waitA = 0;
`endif
`ifndef DELAY_B
   assign waitB = 0;
`endif

   // An independent single-token machine. A pair consists of two atomic
   // moves in the order implied by the priming operation.
   localparam SEED_A = `SEED_A, AGE = `AGE, LATENCY = `LATENCY;
   localparam [`W-1:0] INITIAL = `INITIAL;
   reg live, lastGrant;
   reg [`W-1:0] token, lastAB, lastBA;
   // Use the same inferred history as the public interface. This raw
   // engine also has combinational outputs during synchronous reset.
   wire [`H-1:0] history;
   wire permit;
   MethodGuard gate(.CLK(CLK), .RST_N(RST_N), .method_id(1'b0),
                    .valid(!live || offer), .ready(permit), .history(history));
   wire [1:0] left;
   generate
      if (AGE == 3) assign left = history[0] ? 2 : history[1] ? 1 : 0;
      else if (AGE == 2) assign left = history[0];
      else assign left = 0;
   endgenerate
   wire grant = live && offer && (RST_N ? permit : left == 0);
   wire [`W-1:0] ab = SEED_A ? token : ~token;
   wire [`W-1:0] ba = SEED_A ? token + amount : token;
   wire [`W-1:0] nextA = ~ba;
   wire [`W-1:0] nextB = ab + amount;
   always @(posedge CLK)
     if (!RST_N) begin
        live <= 0;
        lastGrant <= 0;
     end else begin
        live <= 1;
        lastGrant <= grant;
        lastAB <= ab;
        lastBA <= ba;
        if (!live) token <= INITIAL;
        else if (grant) token <= SEED_A ? nextA : nextB;
     end

   wire returned = LATENCY == 1 ? lastGrant : grant;
   wire [`W-1:0] replyAB = LATENCY == 1 ? lastAB : ab;
   wire [`W-1:0] replyBA = LATENCY == 1 ? lastBA : ba;
   wire related = primed == live && (live || !history) &&
                  stateA[`W] == (live && SEED_A) && stateB[`W] == (live && !SEED_A) &&
                  (!live || (SEED_A ? stateA[`W-1:0] : stateB[`W-1:0]) == token) &&
                  waitA == (SEED_A ? left : 0) && waitB == (SEED_A ? 0 : left);
`ifdef INLINE
   wire calls = prime == !live && abFire == grant && baFire == grant;
`else
   wire calls = takeA == grant && takeB == grant &&
                putA == (grant || (!live && SEED_A)) && putB == (grant || (!live && !SEED_A)) &&
                (!takeA || canTakeA) && (!takeB || canTakeB) &&
                (!putA || (canPutA && inA == (live ? nextA : INITIAL))) &&
                (!putB || (canPutB && inB == (live ? nextB : INITIAL)));
`endif
   assign ok = related && calls && accepted == grant &&
               firedAB == returned && firedBA == returned &&
               valueAB == (returned ? replyAB : 0) && valueBA == (returned ? replyBA : 0);
endmodule
`endif
