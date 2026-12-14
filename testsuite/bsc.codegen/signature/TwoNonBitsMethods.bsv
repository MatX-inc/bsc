interface IFC;
   method Action put (Integer x);
   method Real val;
endinterface

(* synthesize *)
module sysTwoNonBitsMethods (IFC);
   method Action put (Integer x);
      noAction;
   endmethod
   method Real val;
      return 0;
   endmethod
endmodule

