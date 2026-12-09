// Action and ActionValue polymorphic BDPI at symbolic width with -use-dpi -> G0143.
import "BDPI" function Action bdpi_act_sym(Bit#(w) x);
import "BDPI" function ActionValue#(Bit#(w)) bdpi_av_sym(Bit#(w) x);

interface BdpiActIfc#(numeric type w);
   method Action push(Bit#(w) x);
   method ActionValue#(Bit#(w)) xfer(Bit#(w) x);
endinterface

(* synthesize *)
module mkBadBdpiAction(BdpiActIfc#(w));
   method Action push(Bit#(w) x);
      bdpi_act_sym(x);
   endmethod
   method ActionValue#(Bit#(w)) xfer(Bit#(w) x);
      let r <- bdpi_av_sym(x);
      return r;
   endmethod
endmodule
