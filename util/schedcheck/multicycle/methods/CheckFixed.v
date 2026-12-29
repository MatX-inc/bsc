// The generated guard is an observer here. The fixed unit receives
// unrestricted requests, including offers while it is busy.
module CheckFixed(input CLK, RST_N, valid, input [7:0] amount, output ok);
   wire ready, grant, actual, pulse, canCall;
   wire [7:0] reply, expected, count, buffered;
   wire [1:0] history, busy;
   MethodGuard gate(.CLK(CLK), .RST_N(RST_N), .valid(valid), .method_id(1'b0),
                    .ready(ready), .grant(grant), .history(history));
   FixedCounter dut(.CLK(CLK), .RST_N(RST_N), .EN_step(valid), .step_x(amount),
                    .RDY_step(actual), .response_valid(pulse), .response(reply),
                    .count(count), .buffered(buffered), .busy(busy));
   mkFixedBody body(.CLK(CLK), .RST_N(RST_N), .EN_step(grant), .step_x(amount),
                    .RDY_step(canCall), .step(expected));

   reg [7:0] delayed;
   always @(posedge CLK) delayed <= expected;
   wire [1:0] held = history[0] ? 2 : history[1] ? 1 : 0;
   // At +2 the pending value commits. The next request may read at +3.
   assign ok = canCall && actual == ready && busy == held &&
               (busy == 0 ? count : buffered) == expected &&
               pulse == history[0] && (!pulse || reply == delayed);
endmodule
