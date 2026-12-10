// Round-2 regression tests for symbolic-width dynamic Vector select and update:
//   - 478.1: out-of-range Action update forwarding must not execute
//   - 478.2: variable-length conditional Array (c ? a2 : a8, c ? a3 : a4) updates
//   - 478.3: M = 12 chained symbolic-width updates stay linear (no 2^M blowup)
//   - 478.4: negative Integer encoded in narrow Bit#(1) index (w = 3 -> -1 -> 1'b1)
//   - 478.5: branch-guarded symbolic fromInteger(valueOf(a)) index at a = 5
//   - 478.8: symbolic-width update of dynamically selected row (even when row OOB)
//   - 478.9: mixed concrete + symbolic-width updates on dynamically selected row
//   - 478.10: disjoint writes under i != j and swap rule (0 G0004 in Yices & STP)
//   - 478.14: out-of-range read returns unspecified value (0xAA), not live element

import Vector::*;

// --- 478.1: Out-of-range Action forwarding guard ---
interface OobActIfc#(numeric type w);
   method Action run(Bool useSym, Bit#(3) uConc, Bit#(w) uSym, Bit#(w) s, Bit#(8) val);
   method Bit#(8) peek;
endinterface

(* synthesize *)
module mkOobActionFwd(OobActIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(8)) r <- mkReg(8'h11);

   method Action run(Bool useSym, Bit#(3) uConc, Bit#(w) uSym, Bit#(w) s, Bit#(8) val);
      Vector#(4, Action) a = replicate(noAction);
      if (useSym)
         a[uSym] = r._write(val);
      else
         a[uConc] = r._write(val);
      a[s];
   endmethod

   method Bit#(8) peek = r;
endmodule

// --- 478.2: Variable-length conditional Array updates ---
interface VarLenArrIfc#(numeric type w);
   method Bit#(8) get(Bool c, Bit#(3) j, Bit#(w) i, Bit#(3) k);
endinterface

(* synthesize *)
module mkVarLenArrUpd(VarLenArrIfc#(w))
   provisos (Add#(1, _w, w));
   method Bit#(8) get(Bool c, Bit#(3) j, Bit#(w) i, Bit#(3) k);
      Bit#(8) a2[2] = {8'h10, 8'h11};
      Bit#(8) a8[8] = {8'h20, 8'h21, 8'h22, 8'h23, 8'h24, 8'h25, 8'h26, 8'h27};
      Array#(Bit#(8)) t = c ? a2 : a8;
      t[j] = 8'hAA;
      t[i] = 8'hBB;
      return t[k];
   endmethod
endmodule

(* synthesize *)
module mkVarLenArr34(VarLenArrIfc#(w));
   method Bit#(8) get(Bool c, Bit#(3) j, Bit#(w) i, Bit#(3) k);
      Bit#(8) a3[3] = {8'h10, 8'h11, 8'h12};
      Bit#(8) a4[4] = {8'h20, 8'h21, 8'h22, 8'h23};
      Array#(Bit#(8)) t = c ? a3 : a4;
      t[j] = 8'hAA;
      t[i] = 8'hBB;
      return t[k];
   endmethod
endmodule

// --- 478.3: M = 12 chained symbolic-width updates (linear growth) ---
interface Chain12Ifc#(numeric type w);
   method Action apply12(Vector#(12, Bit#(w)) idxs, Bit#(8) base);
   method Vector#(8, Bit#(8)) rdAll;
endinterface

(* synthesize *)
module mkChain12Upd(Chain12Ifc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Vector#(8, Bit#(8))) rv <- mkReg(replicate(8'h00));

   method Action apply12(Vector#(12, Bit#(w)) idxs, Bit#(8) base);
      Vector#(8, Bit#(8)) v = rv;
      for (Integer m = 0; m < 12; m = m + 1)
         v[idxs[m]] = base + fromInteger(m);
      rv <= v;
   endmethod

   method Vector#(8, Bit#(8)) rdAll = rv;
endmodule

// --- 478.4: Negative Integer encoded in narrow Bit#(1) index ---
interface NegBit1Ifc#(numeric type w);
   method Bit#(8) sel;
endinterface

(* synthesize *)
module mkNegBit1Idx(NegBit1Ifc#(w));
   Vector#(2, Bit#(8)) v = cons(8'hA0, cons(8'hB1, nil));
   Bit#(1) ix = fromInteger(valueOf(w) - 4);
   method Bit#(8) sel = v[ix];
endmodule

// --- 478.5: Branch-guarded symbolic Bit#(w) fromInteger(valueOf(a)) index ---
interface GuardedSymIdxIfc#(numeric type a, numeric type w);
   method Bit#(8) selGuarded;
endinterface

(* synthesize *)
module mkGuardedSymIdx(GuardedSymIdxIfc#(a, w))
   provisos (Add#(4, _w, w));
   Vector#(4, Bit#(8)) rom = cons(8'h10, cons(8'h20, cons(8'h30, cons(8'h40, nil))));
   Bit#(w) idx = fromInteger(valueOf(a));
   method Bit#(8) selGuarded = (valueOf(a) < 4) ? rom[idx] : 8'hFF;
endmodule

// --- 478.8: Symbolic update on dynamically selected row (including OOB row) ---
interface DynRowUpdIfc#(numeric type w);
   method Bit#(8) row(Bit#(w) i, Bit#(w) j, Bit#(8) x);
endinterface

(* synthesize *)
module mkDynRowUpd(DynRowUpdIfc#(w))
   provisos (Add#(3, _w, w));
   Vector#(5, Vector#(4, Reg#(Bit#(8)))) m <- replicateM(replicateM(mkReg(0)));
   method Bit#(8) row(Bit#(w) i, Bit#(w) j, Bit#(8) x);
      Vector#(5, Vector#(4, Bit#(8))) tbl = map(readVReg, m);
      Vector#(4, Bit#(8)) r = tbl[i];
      r[j] = x;
      return r[j];
   endmethod
endmodule

// --- 478.9: Mixed concrete + symbolic update on dynamically selected table row ---
interface TableRowMixedIfc#(numeric type w);
   method Action put(Bit#(1) j, Bit#(2) k, Bit#(w) i, Bit#(8) x);
   method Bit#(8) get(Bit#(1) j, Bit#(2) k);
endinterface

(* synthesize *)
module mkTableRowMixedUpd(TableRowMixedIfc#(w));
   Reg#(Vector#(2, Vector#(4, Bit#(8)))) rr <- mkReg(replicate(replicate(0)));
   method Action put(Bit#(1) j, Bit#(2) k, Bit#(w) i, Bit#(8) x);
      Vector#(4, Bit#(8)) v = rr[j];
      v[k] = x;
      v[i] = x + 1;
      rr[j] <= v;
   endmethod
   method Bit#(8) get(Bit#(1) j, Bit#(2) k) = rr[j][k];
endmodule

// --- 478.10: Disjoint writes under i != j and swap rule (0 G0004 in Yices & STP) ---
interface WrNeRegsIfc#(numeric type w);
   method Action wrNe(Bit#(w) i, Bit#(w) j, Bit#(8) a, Bit#(8) b);
   method Action triggerSwap(Bit#(w) a, Bit#(w) b);
   method Bit#(32) dumpAll;
endinterface

(* synthesize *)
module mkWrNeRegs(WrNeRegsIfc#(w))
   provisos (Add#(2, _w, w));
   Vector#(4, Reg#(Bit#(8))) regs <- replicateM(mkReg(8'h10));
   Reg#(Bool)    doSwap <- mkReg(False);
   Reg#(Bit#(w)) swapA  <- mkReg(0);
   Reg#(Bit#(w)) swapB  <- mkReg(0);

   rule rSwap (doSwap && swapA != swapB);
      regs[swapA] <= regs[swapB];
      regs[swapB] <= regs[swapA];
      doSwap <= False;
   endrule

   method Action wrNe(Bit#(w) i, Bit#(w) j, Bit#(8) a, Bit#(8) b) if (!doSwap);
      if (i != j) begin
         regs[i] <= a;
         regs[j] <= b;
      end
   endmethod

   method Action triggerSwap(Bit#(w) a, Bit#(w) b) if (!doSwap);
      swapA  <= a;
      swapB  <= b;
      doSwap <= True;
   endmethod

   method Bit#(32) dumpAll = { regs[3], regs[2], regs[1], regs[0] };
endmodule

// --- 478.14: Out-of-range read returns unspecified value (0xAA), not live element ---
interface OobReadIfc#(numeric type w);
   method Bit#(8) sel(Bit#(w) i);
endinterface

(* synthesize *)
module mkOobReadUndet(OobReadIfc#(w));
   Reg#(Vector#(4, Bit#(8))) rv <- mkReg(unpack(32'hD3C2B1A0));
   method Bit#(8) sel(Bit#(w) i) = rv[i];
endmodule

// --- Top-level co-simulation harness ---
(* synthesize *)
module sysSymVecIndexReviewBSV(Empty);
   OobActIfc#(4)  oa4 <- mkOobActionFwd;
   VarLenArrIfc#(2) vl2 <- mkVarLenArrUpd;
   VarLenArrIfc#(3) vl3 <- mkVarLenArrUpd;
   VarLenArrIfc#(5) vl5 <- mkVarLenArrUpd;
   VarLenArrIfc#(3) v34 <- mkVarLenArr34;
   Chain12Ifc#(4)   c12 <- mkChain12Upd;
   NegBit1Ifc#(3)   nb3 <- mkNegBit1Idx;
   NegBit1Ifc#(4)   nb4 <- mkNegBit1Idx;
   NegBit1Ifc#(5)   nb5 <- mkNegBit1Idx;
   GuardedSymIdxIfc#(2, 8) gs2 <- mkGuardedSymIdx;
   GuardedSymIdxIfc#(5, 8) gs5 <- mkGuardedSymIdx;
   DynRowUpdIfc#(3) dr3 <- mkDynRowUpd;
   DynRowUpdIfc#(6) dr6 <- mkDynRowUpd;
   TableRowMixedIfc#(4) tr4 <- mkTableRowMixedUpd;
   WrNeRegsIfc#(5)  wn5 <- mkWrNeRegs;
   OobReadIfc#(4)   or4 <- mkOobReadUndet;
   OobReadIfc#(70)  or70 <- mkOobReadUndet;

   Reg#(Bit#(4)) step <- mkReg(0);

   rule s0 (step == 0);
      // 478.1: OOB u=5, s=5 must NOT overwrite r (stays 0x11)
      oa4.run(False, 3'd5, 4'd0, 4'd5, 8'hEE);
      // 478.3: 12 chained symbolic updates (some in-range, some OOB >= 8)
      Vector#(12, Bit#(4)) idxs = newVector;
      idxs[0]  = 4'd0;  // 0x10
      idxs[1]  = 4'd9;  // OOB -> no-op
      idxs[2]  = 4'd1;  // 0x12
      idxs[3]  = 4'd2;  // 0x13
      idxs[4]  = 4'd15; // OOB -> no-op
      idxs[5]  = 4'd3;  // 0x15
      idxs[6]  = 4'd4;  // 0x16
      idxs[7]  = 4'd5;  // 0x17
      idxs[8]  = 4'd6;  // 0x18
      idxs[9]  = 4'd7;  // 0x19
      idxs[10] = 4'd8;  // OOB -> no-op
      idxs[11] = 4'd2;  // overwrites 2 with 0x1B
      c12.apply12(idxs, 8'h10);
      // 478.9: mixed concrete+symbolic row update
      tr4.put(1'd1, 2'd1, 4'd3, 8'h40);
      // 478.10: disjoint simultaneous writes
      wn5.wrNe(5'd1, 5'd3, 8'hA1, 8'hB3);
      step <= 1;
   endrule

   rule s1 (step == 1);
      $display("oa_oob_conc=%02h", oa4.peek);
      // 478.1: symbolic-symbolic OOB u=5, s=6 must NOT overwrite r
      oa4.run(True, 3'd0, 4'd5, 4'd6, 8'hDD);
      // 478.10: swap regs[1] and regs[3]
      wn5.triggerSwap(5'd1, 5'd3);
      step <= 2;
   endrule

   rule s2 (step == 2);
      $display("oa_oob_sym=%02h", oa4.peek);
      // 478.1: in-range u=2, s=2 MUST write 0x77
      oa4.run(False, 3'd2, 4'd0, 4'd2, 8'h77);
      // First batch of single-port reads
      $display("vl_a=%02h,%02h,%02h,%02h",
               vl2.get(False, 3'd0, 2'd2, 3'd2),
               vl3.get(False, 3'd0, 3'd2, 3'd2),
               vl5.get(False, 3'd0, 5'd2, 3'd2),
               v34.get(False, 3'd0, 3'd3, 3'd3));
      $display("dr_a=%02h,%02h tr_a=%02h or_a=%02h,%02h",
               dr3.row(3'd5, 3'd0, 8'hC0), dr6.row(6'd40, 6'd2, 8'hD2),
               tr4.get(1'd1, 2'd1), or4.sel(4'd1), or70.sel(70'd2));
      step <= 3;
   endrule

   rule s3 (step == 3);
      $display("oa_in=%02h", oa4.peek);
      $display("vl_b=%02h dr_b=%02h,%02h tr_b=%02h or_b=%02h,%02h",
               vl3.get(True, 3'd0, 3'd1, 3'd1),
               dr3.row(3'd6, 3'd2, 8'hC2), dr6.row(6'd0, 6'd3, 8'hD3),
               tr4.get(1'd1, 2'd3),
               or4.sel(4'd5), or70.sel((70'h1 << 64) | 70'd1));
      let cv = c12.rdAll;
      $display("c12=%02h,%02h,%02h,%02h,%02h,%02h,%02h,%02h",
               cv[0], cv[1], cv[2], cv[3], cv[4], cv[5], cv[6], cv[7]);
      $display("nb=%02h,%02h,%02h gs=%02h,%02h",
               nb3.sel, nb4.sel, nb5.sel, gs2.selGuarded, gs5.selGuarded);
      $display("wn5=%08h", wn5.dumpAll);
      step <= 4;
   endrule

   rule s4 (step == 4);
      $display("dr_c=%02h tr_c=%02h",
               dr3.row(3'd7, 3'd3, 8'hC3), tr4.get(1'd0, 2'd1));
      $finish(0);
   endrule
endmodule
