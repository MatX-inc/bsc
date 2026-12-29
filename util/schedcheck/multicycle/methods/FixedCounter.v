// A sealed implementation with its own controller. It has no schedule
// parameters and does not instantiate or consume the generated gate.
module FixedCounter(input CLK, RST_N, EN_step, input [7:0] step_x,
                    output RDY_step, output reg response_valid,
                    output reg [7:0] response);
   reg [7:0] count, buffered;
   reg [1:0] busy;
   assign RDY_step = RST_N && busy == 0;

   always @(posedge CLK)
     if (!RST_N) begin
        busy <= 0;
        count <= 7;
        response_valid <= 0;
     end else begin
        response_valid <= EN_step && RDY_step;
        if (EN_step && RDY_step) begin
           response <= count;
           buffered <= (count ^ step_x) + 1;
           busy <= 2;
        end else if (busy != 0) begin
           busy <= busy - 1;
           if (busy == 1) count <= buffered;
        end
     end
endmodule
