// Regression for uninitialized compound symbolic-width values (UInt#(w),
// Maybe#(Bit#(w))) at w >= 2: must report G0028 rather than ICE on
// PrimUninitBitArray.

interface UIfc#(numeric type w);
   method UInt#(w) get(Bool c);
endinterface

module mkBadUninitUInt(UIfc#(w)) provisos (Add#(2, _k, w));
   method UInt#(w) get(Bool c);
      UInt#(w) x;
      if (c) x = 1;
      return x;
   endmethod
endmodule

interface MIfc#(numeric type w);
   method Maybe#(Bit#(w)) get(Bool c);
endinterface

module mkBadUninitMaybe(MIfc#(w)) provisos (Add#(2, _k, w));
   method Maybe#(Bit#(w)) get(Bool c);
      Maybe#(Bit#(w)) x;
      if (c) x = tagged Valid 1;
      return x;
   endmethod
endmodule
