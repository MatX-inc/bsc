// Interface and library-state coverage: ActionValue, Maybe, Get/Put, reversed
// type parameter order, case arms over Bit#(w), 70-bit $display, mkCReg, and
// TMul#(2, w) port widths.
import GetPut::*;
import FIFOF::*;
import Vector::*;

// Reversed type parameter order between interface and module header.
interface RevIfc#(numeric type b, numeric type a);
   method Action set(Bit#(a) x, Bit#(b) y);
   method Bit#(TAdd#(a, b)) joined();
endinterface

(* synthesize *)
module mkRevPair(RevIfc#(b, a))
   provisos (Add#(1, _a, a), Add#(1, _b, b));
   Reg#(Bit#(a)) ra <- mkReg(0);
   Reg#(Bit#(b)) rb <- mkReg(0);
   method Action set(Bit#(a) x, Bit#(b) y);
      ra <= x;
      rb <= y;
   endmethod
   method Bit#(TAdd#(a, b)) joined() = { ra, rb };
endmodule

interface LibIfc#(numeric type w);
   interface Put#(Maybe#(Bit#(w))) req;
   interface Get#(Bit#(TMul#(2, w))) resp;
   method ActionValue#(Bit#(8)) classify(Bit#(w) x);
   method Action setCReg0(Bit#(w) v);
   method Action bumpCReg1();
   method Bit#(w) readCReg();
   method Action wrVec(Bit#(2) idx, Bit#(w) v);
   method Bit#(w) rdVec(Bit#(2) idx);
endinterface

(* synthesize *)
module mkParamLibState(LibIfc#(w))
   provisos (Add#(1, _w, w));
   FIFOF#(Bit#(TMul#(2, w))) q <- mkSizedFIFOF(4);
   Reg#(Bit#(w)) cr[2] <- mkCReg(2, 0);
   Vector#(4, Reg#(Bit#(w))) vr <- replicateM(mkReg(0));
   Reg#(Bit#(8)) cnt <- mkReg(0);
   Reg#(Bool) logPending <- mkReg(False);
   Reg#(Bit#(w)) lastVal <- mkReg(0);

   rule doLog (logPending);
      $display("lib_put w=%0d v=%h", valueOf(w), lastVal);
      logPending <= False;
   endrule

   interface Put req;
      method Action put(Maybe#(Bit#(w)) mv) if (!logPending);
         if (mv matches tagged Valid .v) begin
            lastVal <= v;
            logPending <= True;
            q.enq({ v, ~v });
         end
      endmethod
   endinterface

   interface Get resp;
      method ActionValue#(Bit#(TMul#(2, w))) get();
         let v = q.first;
         q.deq;
         return v;
      endmethod
   endinterface

   method ActionValue#(Bit#(8)) classify(Bit#(w) x);
      Bit#(8) tag;
      case (x)
         0: tag = 8'hA0;
         1: tag = 8'hA1;
         5: tag = 8'hA5;
         default: tag = 8'hFF;
      endcase
      cnt <= cnt + 1;
      return tag + cnt;
   endmethod

   method Action setCReg0(Bit#(w) v);
      cr[0] <= v;
   endmethod

   method Action bumpCReg1();
      cr[1] <= cr[1] + 1;
   endmethod

   method Bit#(w) readCReg() = cr[1];

   method Action wrVec(Bit#(2) idx, Bit#(w) v);
      vr[idx] <= v;
   endmethod

   method Bit#(w) rdVec(Bit#(2) idx) = vr[idx];
endmodule

(* synthesize *)
module sysParamLibStateBSV(Empty);
   RevIfc#(4, 8) rev <- mkRevPair;
   LibIfc#(5) l5 <- mkParamLibState;
   LibIfc#(40) l40 <- mkParamLibState;
   LibIfc#(70) l70 <- mkParamLibState;
   Reg#(Bit#(3)) step <- mkReg(0);

   rule s0 (step == 0);
      rev.set(8'hAB, 4'hC);
      l5.req.put(tagged Valid 5'h15);
      l5.setCReg0(5'h0E);
      l5.wrVec(2'd2, 5'h1B);
      l40.setCReg0(40'h00_0000_0020);
      l40.wrVec(2'd3, 40'hDE_ADBE_EF01);
      step <= 1;
   endrule

   rule s1 (step == 1);
      l40.req.put(tagged Valid 40'h12_3456_789A);
      l5.bumpCReg1;
      l40.bumpCReg1;
      step <= 2;
   endrule

   rule s2 (step == 2);
      l70.req.put(tagged Valid 70'h3F_1122_3344_5566_7788);
      step <= 3;
   endrule

   rule s3 (step == 3);
      // Let l70.doLog finish on this cycle before final summary.
      step <= 4;
   endrule

   rule s4 (step == 4);
      let r5  <- l5.resp.get;
      let r40 <- l40.resp.get;
      let r70 <- l70.resp.get;
      let c5  <- l5.classify(5'd5);
      let c40 <- l40.classify(40'd1);
      let c70 <- l70.classify(70'd9);
      $display("rev=%03h r5=%03h r40=%020h r70=%035h cls=%02h,%02h,%02h cr=%02h,%010h vr=%02h,%010h",
               rev.joined, r5, r40, r70, c5, c40, c70, l5.readCReg, l40.readCReg,
               l5.rdVec(2'd2), l40.rdVec(2'd3));
      $finish(0);
   endrule
endmodule
