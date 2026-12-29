// Public one-slot service. The caller asserts an enable only when ready.
// The final two outputs are witnesses for the inductive relation.
module SlotLaw #(parameter AGE = 0)
   (input CLK, RST_N, input [`W-1:0] enq_x, input EN_enq, EN_deq,
    output RDY_enq, RDY_deq, output [`W-1:0] deq,
    output reg [`W:0] contents, output reg [1:0] pending);
   wire full = contents[`W];
   assign RDY_enq = !full || (AGE != 0 && EN_deq);
   assign RDY_deq = full ? pending == 0 : (AGE == 0 && EN_enq);
   // A disabled result still contributes a possible physical path.
   assign deq = (AGE == 0 && !full) ? enq_x : contents[`W-1:0];

   always @(posedge CLK)
     if (!RST_N) begin
        contents <= 0;
        pending <= 0;
     end else begin
        // Simultaneous transfers replace a full head or bypass an empty slot.
        if (EN_enq && (!EN_deq || full)) contents <= {1'b1, enq_x};
        else if (EN_deq) contents <= 0;
        if (EN_enq) pending <= AGE > 1 ? AGE - 1 : 0;
        else if (pending != 0) pending <= pending - 1;
     end
endmodule
