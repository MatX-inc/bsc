// Polymorphic BDPI called at symbolic width (VPI / Bluesim; -use-dpi is
// rejected with G0143 in contracts/BadBdpiDpiBSV.bsv).
// Uses non-commutative multi-word subtraction across 8-bit, 40-bit, and 70-bit
// instances to verify argument order, word-boundary borrows, and tUInt8/tUInt64/tUWide.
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
   BdpiSymIfc#(8)  b8  <- mkBdpiSym;
   BdpiSymIfc#(40) b40 <- mkBdpiSym;
   BdpiSymIfc#(70) b70 <- mkBdpiSym;
   rule r;
      $display("b8=%02h b40=%010h b70=%018h",
               b8.apply(8'hA5, 8'h3C),
               b40.apply(40'h12_0000_0005, 40'h01_0000_0009),
               b70.apply(70'h2A_FEDC_BA98_7654_3210, 70'h15_0123_4567_89AB_CDEF));
      $finish(0);
   endrule
endmodule
