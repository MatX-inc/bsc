// Polymorphic BDPI called at symbolic width (VPI / Bluesim; -use-dpi is
// rejected with G0143 in contracts/BadBdpiDpiBSV.bsv).
import "BDPI" function Bit#(w) bdpi_xor_sym(Bit#(w) a, Bit#(w) b, Bit#(32) wbits);

interface BdpiSymIfc#(numeric type w);
   method Bit#(w) apply(Bit#(w) a, Bit#(w) b);
endinterface

(* synthesize *)
module mkBdpiSym(BdpiSymIfc#(w));
   method Bit#(w) apply(Bit#(w) a, Bit#(w) b);
      return bdpi_xor_sym(a, b, fromInteger(valueOf(w)));
   endmethod
endmodule

(* synthesize *)
module sysBdpiSymBSV(Empty);
   BdpiSymIfc#(8) b8 <- mkBdpiSym;
   BdpiSymIfc#(70) b70 <- mkBdpiSym;
   rule r;
      $display("b8=%02h b70=%018h",
               b8.apply(8'hA5, 8'h3C),
               b70.apply(70'h2A_FEDC_BA98_7654_3210, 70'h15_0123_4567_89AB_CDEF));
      $finish(0);
   endrule
endmodule
