import Complex::*;

(* synthesize *)
module sysLibDerivedBits ();
  Reg#(Complex#(UInt#(5))) rg <- mkRegU;

  rule r;
     rg <= Complex { rel: rg.img, img: rg.rel + rg.img };
  endrule

endmodule

// ---------------------------------------------------------------------------

