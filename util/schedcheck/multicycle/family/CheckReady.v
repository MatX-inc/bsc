// Compare the actual client boundary to the emitted atomic method. State
// and history are exposed only on the proof copy. The invariant checks
// ready even on clocks when the caller supplies no request.
module CheckReady(input CLK, RST_N, offer, input [`W-1:0] amount, output ok);
   localparam SEED_A = `SEED_A, LATENCY = `LATENCY;
   wire ready, returned, primed, accepted, firedAB, firedBA;
   wire [`W-1:0] ab, ba;
   wire [`W:0] stateA, stateB;
   wire [`H-1:0] history;
   wire [1:0] pending;
   mkExchangeReady dut(.CLK(CLK), .RST_N(RST_N), .EN_exchange(offer),
                       .exchange_amount(amount), .RDY_exchange(ready),
                       .response_valid(returned), .valueAB(ab), .valueBA(ba),
                       .tapLive(primed), .tapGrant(accepted),
                       .tapAB(firedAB), .tapBA(firedBA), .tapHistory(history),
`ifdef DELAY
                       .tapWait(pending),
`endif
`ifdef SPLIT
                       .tapFullA(stateA[`W]), .tapDataA(stateA[`W-1:0]),
                       .tapFullB(stateB[`W]), .tapDataB(stateB[`W-1:0])
`else
                       .tapStateA(stateA), .tapStateB(stateB)
`endif
                       );
`ifndef DELAY
   assign pending = 0;
`endif
   wire [1:0] encoded;
   generate
      if (`AGE == 3) assign encoded = history[0] ? 2 : history[1] ? 1 : 0;
      else if (`AGE == 2) assign encoded = history[0];
      else assign encoded = 0;
   endgenerate

   wire enable = ready && offer;
   wire [2*`W-1:0] reply;
   wire canCall;
   mkExchangeBody body(.CLK(CLK), .RST_N(RST_N), .EN_exchange(enable),
                       .exchange_amount(amount), .exchange(reply), .RDY_exchange(canCall));
   // The method returns the original token in the first transfer.
   wire [`W-1:0] token = SEED_A ? reply[2*`W-1:`W] : reply[`W-1:0];
   reg live, last;
   reg [2*`W-1:0] delayed;
   always @(posedge CLK)
     if (!RST_N) begin
        live <= 0;
        last <= 0;
     end else begin
        live <= 1;
        last <= enable;
        delayed <= reply;
     end

   wire pulse = LATENCY == 1 ? last : enable;
   wire [2*`W-1:0] expected = LATENCY == 1 ? delayed : reply;
   wire invariant = primed == live && (live || !history) && encoded == pending &&
                    stateA[`W] == (live && SEED_A) && stateB[`W] == (live && !SEED_A) &&
                    token == (live ? (SEED_A ? stateA[`W-1:0] : stateB[`W-1:0]) : `INITIAL);
   assign ok = invariant && canCall && ready == (RST_N && live && !pending) &&
               accepted == enable && firedAB == pulse && firedBA == pulse &&
               returned == (RST_N && pulse) && (!pulse || {ab,ba} == expected);
endmodule
