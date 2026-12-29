import FIFO::*;

interface EMuxLut;
   method Bit#(8) lookup(Bit#(8) x);
endinterface

(* synthesize *)
module mkEMuxLut(EMuxLut);
   Reg#(Bit#(8)) mask <- mkReg(8'h5a);
   method Bit#(8) lookup(Bit#(8) x);
      return x ^ mask;
   endmethod
endmodule

interface EMuxSink;
   method Action put(Bit#(8) x);
   method Action drain();
   method Bit#(8) peek();
endinterface

// FIFO.enq conflicts with itself (put C put), so non-disjoint callers in
// mkEMuxTop are arbitrated into excl_set -> ParallelMux.
(* synthesize *)
module mkESink(EMuxSink);
   FIFO#(Bit#(8)) f <- mkFIFO;
   Reg#(Bit#(8)) last <- mkReg(0);
   method Action put(Bit#(8) x);
      f.enq(x);
   endmethod
   method Action drain();
      f.deq;
      last <= f.first;
   endmethod
   method Bit#(8) peek() = last;
endmodule

interface EMuxTop;
   method Action drive(Bit#(12) sel, Bit#(8) a, Bit#(8) b, Bit#(8) c);
   method Action overrideShadow(Bit#(8) x);
   method Bit#(8) result();
endinterface

// Exercises RAT MuxArb persistence in .ba across:
//   * lut.lookup: 3 disjoint callers on a 1-port value method (disj_set -> ParallelMux)
//   * sink.put: 3 non-disjoint conflicting callers (excl_set -> ParallelMux)
//   * cr._write: 3 non-disjoint SBR callers on Reg (not exclusive -> PriorityMux)
//   * cfReg._write: (* conflict_free *) rules with AAddSchedAssumps wires (DirectPort + PriorityMux);
//     the two writes are ordered, so their condition wires are only written
//   * cfSink.put: (* conflict_free *) rules that call a self-conflicting method, so
//     AAddSchedAssumps adds a run-time check that reads the condition wires (DirectPort)
//   * shadowReg._write: action method shadowed by an always-enabled SBR rule
//     (PriorityMux arm-dropping marks overrideShadow ports unused in getIOPropsA)
(* synthesize *)
(* descending_urgency = "sink_from_a, sink_from_b, sink_from_c" *)
(* execution_order = "overrideShadow, shadow_always" *)
module mkEMuxTop(EMuxTop);
   Reg#(Bit#(8)) cr <- mkReg(0);
   Reg#(Bit#(8)) cfReg <- mkReg(0);
   Reg#(Bit#(8)) shadowReg <- mkReg(0);
   Reg#(Bit#(8)) lv <- mkReg(0);
   EMuxLut lut <- mkEMuxLut;
   EMuxSink sink <- mkESink;
   EMuxSink cfSink <- mkESink;

   Reg#(Bit#(12)) mode <- mkReg(0);
   Reg#(Bit#(8)) valA <- mkReg(0);
   Reg#(Bit#(8)) valB <- mkReg(0);
   Reg#(Bit#(8)) valC <- mkReg(0);

   rule drain_sink;
      sink.drain();
   endrule

   rule lut_from_a (mode[1:0] == 2'd1);
      lv <= lut.lookup(valA);
   endrule

   rule lut_from_b (mode[1:0] == 2'd2);
      lv <= lut.lookup(valB);
   endrule

   rule lut_from_c (mode[1:0] == 2'd3);
      lv <= lut.lookup(valC);
   endrule

   rule sink_from_a (mode[2] == 1);
      sink.put(valA + 3);
   endrule

   rule sink_from_b (mode[3] == 1);
      sink.put(valB + 4);
   endrule

   rule sink_from_c (mode[4] == 1);
      sink.put(valC + 5);
   endrule

   rule cr_from_a (mode[5] == 1);
      cr <= valA + 1;
   endrule

   rule cr_from_b (mode[6] == 1);
      cr <= valB + 2;
   endrule

   rule cr_from_c (mode[7] == 1);
      cr <= valC + 3;
   endrule

   (* conflict_free = "cf_from_a, cf_from_b" *)
   rule cf_from_a (mode[8] == 1);
      if (valA[0] == 0)
         cfReg <= valA + 5;
   endrule

   rule cf_from_b (mode[9] == 1);
      if (valB[0] == 1)
         cfReg <= valB + 6;
   endrule

   (* conflict_free = "cfput_from_a, cfput_from_b" *)
   rule cfput_from_a (mode[10] == 1);
      if (valA[0] == 0)
         cfSink.put(valA + 7);
   endrule

   rule cfput_from_b (mode[11] == 1);
      if (valB[0] == 1)
         cfSink.put(valB + 8);
   endrule

   rule shadow_always;
      shadowReg <= lv;
   endrule

   method Action drive(Bit#(12) sel, Bit#(8) a, Bit#(8) b, Bit#(8) c);
      mode <= sel;
      valA <= a;
      valB <= b;
      valC <= c;
   endmethod

   method Action overrideShadow(Bit#(8) x);
      shadowReg <= x;
   endmethod

   method Bit#(8) result();
      return sink.peek() ^ cr ^ cfReg ^ shadowReg ^ lv;
   endmethod
endmodule
