// This boundary accepts exactly EN_exchange && RDY_exchange. The one
// internal prime occupies the same admission position as a transfer.
// No client-visible method, clock counter or pin is needed for prime.
module mkExchangeReady(input CLK, RST_N, EN_exchange,
                       input [`W-1:0] exchange_amount,
                       output RDY_exchange, response_valid,
                       output [`W-1:0] valueAB, valueBA);
   wire primed, allow, issue, accepted, firedAB, firedBA;
   MethodGuard gate(.CLK(CLK), .RST_N(RST_N), .method_id(1'b0),
                    .valid(!primed || EN_exchange), .ready(allow), .grant(issue));
   assign RDY_exchange = primed && allow;
   mkTop engine(.CLK(CLK), .RST_N(RST_N),
                .drive_offer(primed && issue), .drive_amount(exchange_amount),
                .primed(primed), .accepted(accepted),
                .firedAB(firedAB), .firedBA(firedBA), .valueAB(valueAB), .valueBA(valueBA));
   assign response_valid = RST_N && firedAB && firedBA;
endmodule
