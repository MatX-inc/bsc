// Exercise reset during traffic, consecutive requests, bubbles and wraparound.
module Bench;
   reg CLK, RST_N, offer;
   reg [`W-1:0] amount;
   wire primed, accepted, firedAB, firedBA;
   wire [`W-1:0] valueAB, valueBA;
   mkTop dut(.CLK(CLK), .RST_N(RST_N), .drive_offer(offer), .drive_amount(amount),
             .primed(primed), .accepted(accepted), .firedAB(firedAB), .firedBA(firedBA),
             .valueAB(valueAB), .valueBA(valueBA));
   integer t;
   initial begin
      CLK = 0;
      for (t = 0; t < 64; t = t + 1) begin
         RST_N = t != 0 && t != 28 && t != 29;
         offer = t < 15 || (t % 5) >= 2;
         amount = t * 23 + 19;
         #5;
         $display("%0d %0d %0d %0d %0d %0d %0d %0d %0d %0d",
                  t, RST_N, offer, amount, primed, accepted, firedAB, firedBA, valueAB, valueBA);
         CLK = 1;
         #5;
         CLK = 0;
      end
      $finish;
   end
endmodule
