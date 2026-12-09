// Specialization equivalence oracle for PR #480 (480.26):
// Compares pure ICSymArray combinators elaborated under (* synthesize *)
// (symbolic n) against concrete specialization (no synthesize) across every
// in-range lane for lengths n = 0, 1, 2, and 4 using an explicit runtime index.

import Vector::*;

// Length-0-capable combinators (no Bit#(TMul#(n, 8)) port so n=0 instantiates cleanly)
interface VecZeroOracleIfc#(numeric type n);
   method Bit#(8) selGenWith(Bit#(4) idx);
   method Bit#(8) selReplicate(Bit#(8) c, Bit#(4) idx);
   method Bit#(8) selConsGen(Bit#(8) x, Bit#(4) idx);
   method Bit#(8) selAppendGen(Bit#(16) r2, Bit#(4) idx);
   method Bit#(8) zeroRowTransLen;
endinterface

module mkVecZeroOracleBody(VecZeroOracleIfc#(n));
   method Bit#(8) selGenWith(Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(i * 7 + 3);
      Vector#(n, Bit#(8)) v = genWith(f);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 8'h00;
   endmethod
   method Bit#(8) selReplicate(Bit#(8) c, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = replicate(c);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 8'h00;
   endmethod
   method Bit#(8) selConsGen(Bit#(8) x, Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(i + 1);
      Vector#(n, Bit#(8)) v = genWith(f);
      Vector#(TAdd#(1, n), Bit#(8)) c = cons(x, v);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) + 1)) ? c[idx] : 8'h00;
   endmethod
   method Bit#(8) selAppendGen(Bit#(16) r2, Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(i + 1);
      Vector#(n, Bit#(8)) v1 = genWith(f);
      Vector#(2, Bit#(8)) v2 = unpack(r2);
      Vector#(TAdd#(n, 2), Bit#(8)) a = append(v1, v2);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) + 2)) ? a[idx] : 8'h00;
   endmethod
   method Bit#(8) zeroRowTransLen;
      Vector#(0, Vector#(n, Bit#(8))) zrows = nil;
      return fromInteger(arrayLength(vectorToArray(transpose(zrows))));
   endmethod
endmodule

(* synthesize *)
module mkVecZeroOracleSym(VecZeroOracleIfc#(n));
   VecZeroOracleIfc#(n) body <- mkVecZeroOracleBody;
   return body;
endmodule

module mkVecZeroOracleConc(VecZeroOracleIfc#(n));
   VecZeroOracleIfc#(n) body <- mkVecZeroOracleBody;
   return body;
endmodule

interface VecOracleIfc#(numeric type n);
   method Bit#(8) selGenWith(Bit#(4) idx);
   method Bit#(8) selReplicate(Bit#(8) c, Bit#(4) idx);
   method Bit#(8) selMap(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selReverse(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selZipWith(Bit#(TMul#(n, 8)) r1, Bit#(TMul#(n, 8)) r2, Bit#(4) idx);
   method Bit#(8) selRotate(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selRotateR(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selShift0(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
   method Bit#(8) selShiftN(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
   method Bit#(8) selCons(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
   method Bit#(8) selAppend(Bit#(TMul#(n, 8)) r1, Bit#(16) r2, Bit#(4) idx);
   method Bit#(8) selConcat(Bit#(TMul#(n, 16)) raw, Bit#(4) idx);
   method Bit#(8) selTranspose(Bit#(TMul#(n, 16)) raw, Bit#(4) rIdx, Bit#(4) cIdx);
   method Bit#(8) selUpdate(Bit#(TMul#(n, 8)) raw, Bit#(4) ui, Bit#(8) uv, Bit#(4) ri);
   method Bit#(8) zeroRowTransLen;
   method Bit#(TMul#(n, 8)) packRoundTrip(Bit#(TMul#(n, 8)) raw);
   method Bit#(TMul#(n, 8)) packRevRev(Bit#(TMul#(n, 8)) raw);
endinterface

module mkVecOracleBody(VecOracleIfc#(n));
   method Bit#(8) selGenWith(Bit#(4) idx);
      function Bit#(8) f(Integer i) = fromInteger(i * 7 + 3);
      Vector#(n, Bit#(8)) v = genWith(f);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 8'h00;
   endmethod
   method Bit#(8) selReplicate(Bit#(8) c, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = replicate(c);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? v[idx] : 8'h00;
   endmethod
   method Bit#(8) selMap(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      function Bit#(8) f(Bit#(8) x) = x ^ 8'h5A;
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(n, Bit#(8)) m = map(f, v);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? m[idx] : 8'h00;
   endmethod
   method Bit#(8) selReverse(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? reverse(v)[idx] : 8'h00;
   endmethod
   method Bit#(8) selZipWith(Bit#(TMul#(n, 8)) r1, Bit#(TMul#(n, 8)) r2, Bit#(4) idx);
      function Bit#(8) f(Bit#(8) a, Bit#(8) b) = a + b;
      Vector#(n, Bit#(8)) v1 = unpack(r1);
      Vector#(n, Bit#(8)) v2 = unpack(r2);
      Vector#(n, Bit#(8)) z  = zipWith(f, v1, v2);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? z[idx] : 8'h00;
   endmethod
   method Bit#(8) selRotate(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? rotate(v)[idx] : 8'h00;
   endmethod
   method Bit#(8) selRotateR(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? rotateR(v)[idx] : 8'h00;
   endmethod
   method Bit#(8) selShift0(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? shiftInAt0(v, x)[idx] : 8'h00;
   endmethod
   method Bit#(8) selShiftN(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n))) ? shiftInAtN(v, x)[idx] : 8'h00;
   endmethod
   method Bit#(8) selCons(Bit#(TMul#(n, 8)) raw, Bit#(8) x, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(TAdd#(1, n), Bit#(8)) c = cons(x, v);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) + 1)) ? c[idx] : 8'h00;
   endmethod
   method Bit#(8) selAppend(Bit#(TMul#(n, 8)) r1, Bit#(16) r2, Bit#(4) idx);
      Vector#(n, Bit#(8)) v1 = unpack(r1);
      Vector#(2, Bit#(8)) v2 = unpack(r2);
      Vector#(TAdd#(n, 2), Bit#(8)) a = append(v1, v2);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) + 2)) ? a[idx] : 8'h00;
   endmethod
   method Bit#(8) selConcat(Bit#(TMul#(n, 16)) raw, Bit#(4) idx);
      Vector#(n, Vector#(2, Bit#(8))) rows = unpack(raw);
      Vector#(TMul#(n, 2), Bit#(8)) flat = concat(rows);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) * 2)) ? flat[idx] : 8'h00;
   endmethod
   method Bit#(8) selTranspose(Bit#(TMul#(n, 16)) raw, Bit#(4) rIdx, Bit#(4) cIdx);
      Vector#(n, Vector#(2, Bit#(8))) rows = unpack(raw);
      Vector#(2, Vector#(n, Bit#(8))) cols = transpose(rows);
      Bit#(32) cIdx32 = zeroExtend(cIdx);
      return (rIdx < 2 && cIdx32 < fromInteger(valueOf(n))) ? cols[rIdx][cIdx] : 8'h00;
   endmethod
   method Bit#(8) selUpdate(Bit#(TMul#(n, 8)) raw, Bit#(4) ui, Bit#(8) uv, Bit#(4) ri);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(n, Bit#(8)) u = update(v, ui, uv);
      Bit#(32) ri32 = zeroExtend(ri);
      return (ri32 < fromInteger(valueOf(n))) ? u[ri] : 8'h00;
   endmethod
   method Bit#(8) zeroRowTransLen;
      Vector#(0, Vector#(n, Bit#(8))) zrows = nil;
      return fromInteger(arrayLength(vectorToArray(transpose(zrows))));
   endmethod
   method Bit#(TMul#(n, 8)) packRoundTrip(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      return pack(v);
   endmethod
   method Bit#(TMul#(n, 8)) packRevRev(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      return pack(reverse(reverse(v)));
   endmethod
endmodule

(* synthesize *)
module mkVecOracleSym(VecOracleIfc#(n));
   VecOracleIfc#(n) body <- mkVecOracleBody;
   return body;
endmodule

module mkVecOracleConc(VecOracleIfc#(n));
   VecOracleIfc#(n) body <- mkVecOracleBody;
   return body;
endmodule

// Non-empty slice combinators (take, drop, takeAt, tail, init, head, last)
interface VecSliceOracleIfc#(numeric type n);
   method Bit#(8) selTake2(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selDrop1(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selTakeAt1(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selTail(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) selInit(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
   method Bit#(8) getHead(Bit#(TMul#(n, 8)) raw);
   method Bit#(8) getLast(Bit#(TMul#(n, 8)) raw);
   method Bit#(16) packTake2(Bit#(TMul#(n, 8)) raw);
endinterface

module mkVecSliceBody(VecSliceOracleIfc#(n)) provisos (Add#(2, _k, n), Add#(1, _m, n));
   method Bit#(8) selTake2(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(2, Bit#(8)) t = take(v);
      return (idx < 2) ? t[idx] : 0;
   endmethod
   method Bit#(8) selDrop1(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(TSub#(n, 1), Bit#(8)) d = drop(v);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) - 1)) ? d[idx] : 0;
   endmethod
   method Bit#(8) selTakeAt1(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(1, Bit#(8)) s = takeAt(1, v);
      return (idx < 1) ? s[idx] : 0;
   endmethod
   method Bit#(8) selTail(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) - 1)) ? tail(v)[idx] : 0;
   endmethod
   method Bit#(8) selInit(Bit#(TMul#(n, 8)) raw, Bit#(4) idx);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Bit#(32) idx32 = zeroExtend(idx);
      return (idx32 < fromInteger(valueOf(n) - 1)) ? init(v)[idx] : 0;
   endmethod
   method Bit#(8) getHead(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      return head(v);
   endmethod
   method Bit#(8) getLast(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      return last(v);
   endmethod
   method Bit#(16) packTake2(Bit#(TMul#(n, 8)) raw);
      Vector#(n, Bit#(8)) v = unpack(raw);
      Vector#(2, Bit#(8)) t = take(v);
      return pack(t);
   endmethod
endmodule

(* synthesize *)
module mkVecSliceSym(VecSliceOracleIfc#(n)) provisos (Add#(2, _k, n), Add#(1, _m, n));
   VecSliceOracleIfc#(n) body <- mkVecSliceBody;
   return body;
endmodule

module mkVecSliceConc(VecSliceOracleIfc#(n)) provisos (Add#(2, _k, n), Add#(1, _m, n));
   VecSliceOracleIfc#(n) body <- mkVecSliceBody;
   return body;
endmodule

(* synthesize *)
module sysSymVecSpecEquivBSV(Empty);
   VecZeroOracleIfc#(0) zSym0 <- mkVecZeroOracleSym;
   VecZeroOracleIfc#(0) zCnc0 <- mkVecZeroOracleConc;
   VecZeroOracleIfc#(3) zSym3 <- mkVecZeroOracleSym;
   VecZeroOracleIfc#(3) zCnc3 <- mkVecZeroOracleConc;
   VecOracleIfc#(1) sym1 <- mkVecOracleSym;
   VecOracleIfc#(1) cnc1 <- mkVecOracleConc;
   VecOracleIfc#(2) sym2 <- mkVecOracleSym;
   VecOracleIfc#(2) cnc2 <- mkVecOracleConc;
   VecOracleIfc#(4) sym4 <- mkVecOracleSym;
   VecOracleIfc#(4) cnc4 <- mkVecOracleConc;

   VecSliceOracleIfc#(2) sSym2 <- mkVecSliceSym;
   VecSliceOracleIfc#(2) sCnc2 <- mkVecSliceConc;
   VecSliceOracleIfc#(4) sSym4 <- mkVecSliceSym;
   VecSliceOracleIfc#(4) sCnc4 <- mkVecSliceConc;

   Reg#(Bit#(4)) idx <- mkReg(0);
   Reg#(Bit#(1)) trRow <- mkReg(0);
   Reg#(Bit#(32)) mismatches <- mkReg(0);

   rule step (idx < 8);
      Bit#(32) errs = 0;

      // n = 0 and n = 3 zero-capable combinators (incl. zero-row transpose)
      if (zSym0.selGenWith(idx) != zCnc0.selGenWith(idx)) begin $display("MISMATCH n0_gen"); errs = errs + 1; end
      if (zSym0.selReplicate(8'h5C, idx) != zCnc0.selReplicate(8'h5C, idx)) begin $display("MISMATCH n0_rep"); errs = errs + 1; end
      if (zSym0.selConsGen(8'hAA, idx) != zCnc0.selConsGen(8'hAA, idx)) begin $display("MISMATCH n0_cons"); errs = errs + 1; end
      if (zSym0.selAppendGen(16'hBEEF, idx) != zCnc0.selAppendGen(16'hBEEF, idx)) begin $display("MISMATCH n0_app"); errs = errs + 1; end
      if (zSym0.zeroRowTransLen != zCnc0.zeroRowTransLen) begin $display("MISMATCH n0_ztr"); errs = errs + 1; end
      if (zSym3.zeroRowTransLen != zCnc3.zeroRowTransLen) begin $display("MISMATCH n3_ztr"); errs = errs + 1; end

      // n = 1
      Bit#(8)  r1a = 8'h37;
      Bit#(8)  r1b = 8'h11;
      Bit#(16) r1w = 16'hCAFE;
      if (sym1.selGenWith(idx) != cnc1.selGenWith(idx)) begin $display("MISMATCH n1_gen"); errs = errs + 1; end
      if (sym1.selReplicate(8'h5C, idx) != cnc1.selReplicate(8'h5C, idx)) begin $display("MISMATCH n1_rep"); errs = errs + 1; end
      if (sym1.selMap(r1a, idx) != cnc1.selMap(r1a, idx)) begin $display("MISMATCH n1_map"); errs = errs + 1; end
      if (sym1.selReverse(r1a, idx) != cnc1.selReverse(r1a, idx)) begin $display("MISMATCH n1_rev"); errs = errs + 1; end
      if (sym1.selZipWith(r1a, r1b, idx) != cnc1.selZipWith(r1a, r1b, idx)) begin $display("MISMATCH n1_zip"); errs = errs + 1; end
      if (sym1.selRotate(r1a, idx) != cnc1.selRotate(r1a, idx)) begin $display("MISMATCH n1_rot"); errs = errs + 1; end
      if (sym1.selRotateR(r1a, idx) != cnc1.selRotateR(r1a, idx)) begin $display("MISMATCH n1_rotR"); errs = errs + 1; end
      if (sym1.selShift0(r1a, 8'h99, idx) != cnc1.selShift0(r1a, 8'h99, idx)) begin $display("MISMATCH n1_sh0"); errs = errs + 1; end
      if (sym1.selShiftN(r1a, 8'h99, idx) != cnc1.selShiftN(r1a, 8'h99, idx)) begin $display("MISMATCH n1_shN"); errs = errs + 1; end
      if (sym1.selCons(r1a, 8'hAA, idx) != cnc1.selCons(r1a, 8'hAA, idx)) begin $display("MISMATCH n1_cons"); errs = errs + 1; end
      if (sym1.selAppend(r1a, 16'hBEEF, idx) != cnc1.selAppend(r1a, 16'hBEEF, idx)) begin $display("MISMATCH n1_app"); errs = errs + 1; end
      if (sym1.selConcat(r1w, idx) != cnc1.selConcat(r1w, idx)) begin $display("MISMATCH n1_cat"); errs = errs + 1; end
      if (sym1.selTranspose(r1w, zeroExtend(trRow), idx) != cnc1.selTranspose(r1w, zeroExtend(trRow), idx)) begin $display("MISMATCH n1_tr"); errs = errs + 1; end
      if (sym1.selUpdate(r1a, 0, 8'h7E, idx) != cnc1.selUpdate(r1a, 0, 8'h7E, idx)) begin $display("MISMATCH n1_upd"); errs = errs + 1; end
      if (sym1.zeroRowTransLen != cnc1.zeroRowTransLen) begin $display("MISMATCH n1_ztr"); errs = errs + 1; end
      if (sym1.packRoundTrip(r1a) != cnc1.packRoundTrip(r1a)) begin $display("MISMATCH n1_prt"); errs = errs + 1; end
      if (sym1.packRevRev(r1a) != cnc1.packRevRev(r1a)) begin $display("MISMATCH n1_prr"); errs = errs + 1; end

      // n = 2
      Bit#(16) r2a = 16'h2211;
      Bit#(16) r2b = 16'h0503;
      Bit#(32) r2w = 32'h44332211;
      if (sym2.selGenWith(idx) != cnc2.selGenWith(idx)) begin $display("MISMATCH n2_gen"); errs = errs + 1; end
      if (sym2.selReplicate(8'h5C, idx) != cnc2.selReplicate(8'h5C, idx)) begin $display("MISMATCH n2_rep"); errs = errs + 1; end
      if (sym2.selMap(r2a, idx) != cnc2.selMap(r2a, idx)) begin $display("MISMATCH n2_map"); errs = errs + 1; end
      if (sym2.selReverse(r2a, idx) != cnc2.selReverse(r2a, idx)) begin $display("MISMATCH n2_rev"); errs = errs + 1; end
      if (sym2.selZipWith(r2a, r2b, idx) != cnc2.selZipWith(r2a, r2b, idx)) begin $display("MISMATCH n2_zip"); errs = errs + 1; end
      if (sym2.selRotate(r2a, idx) != cnc2.selRotate(r2a, idx)) begin $display("MISMATCH n2_rot"); errs = errs + 1; end
      if (sym2.selRotateR(r2a, idx) != cnc2.selRotateR(r2a, idx)) begin $display("MISMATCH n2_rotR"); errs = errs + 1; end
      if (sym2.selShift0(r2a, 8'h99, idx) != cnc2.selShift0(r2a, 8'h99, idx)) begin $display("MISMATCH n2_sh0"); errs = errs + 1; end
      if (sym2.selShiftN(r2a, 8'h99, idx) != cnc2.selShiftN(r2a, 8'h99, idx)) begin $display("MISMATCH n2_shN"); errs = errs + 1; end
      if (sym2.selCons(r2a, 8'hAA, idx) != cnc2.selCons(r2a, 8'hAA, idx)) begin $display("MISMATCH n2_cons"); errs = errs + 1; end
      if (sym2.selAppend(r2a, 16'hBEEF, idx) != cnc2.selAppend(r2a, 16'hBEEF, idx)) begin $display("MISMATCH n2_app"); errs = errs + 1; end
      if (sym2.selConcat(r2w, idx) != cnc2.selConcat(r2w, idx)) begin $display("MISMATCH n2_cat"); errs = errs + 1; end
      if (sym2.selTranspose(r2w, zeroExtend(trRow), idx) != cnc2.selTranspose(r2w, zeroExtend(trRow), idx)) begin $display("MISMATCH n2_tr"); errs = errs + 1; end
      if (sym2.selUpdate(r2a, 1, 8'h7E, idx) != cnc2.selUpdate(r2a, 1, 8'h7E, idx)) begin $display("MISMATCH n2_upd"); errs = errs + 1; end
      if (sym2.zeroRowTransLen != cnc2.zeroRowTransLen) begin $display("MISMATCH n2_ztr"); errs = errs + 1; end
      if (sym2.packRoundTrip(r2a) != cnc2.packRoundTrip(r2a)) begin $display("MISMATCH n2_prt"); errs = errs + 1; end
      if (sym2.packRevRev(r2a) != cnc2.packRevRev(r2a)) begin $display("MISMATCH n2_prr"); errs = errs + 1; end
      if (sSym2.selTake2(r2a, idx) != sCnc2.selTake2(r2a, idx)) begin $display("MISMATCH n2_take"); errs = errs + 1; end
      if (sSym2.selDrop1(r2a, idx) != sCnc2.selDrop1(r2a, idx)) begin $display("MISMATCH n2_drop"); errs = errs + 1; end
      if (sSym2.selTakeAt1(r2a, idx) != sCnc2.selTakeAt1(r2a, idx)) begin $display("MISMATCH n2_tkat"); errs = errs + 1; end
      if (sSym2.selTail(r2a, idx) != sCnc2.selTail(r2a, idx)) begin $display("MISMATCH n2_tail"); errs = errs + 1; end
      if (sSym2.selInit(r2a, idx) != sCnc2.selInit(r2a, idx)) begin $display("MISMATCH n2_init"); errs = errs + 1; end
      if (sSym2.getHead(r2a) != sCnc2.getHead(r2a)) begin $display("MISMATCH n2_head"); errs = errs + 1; end
      if (sSym2.getLast(r2a) != sCnc2.getLast(r2a)) begin $display("MISMATCH n2_last"); errs = errs + 1; end
      if (sSym2.packTake2(r2a) != sCnc2.packTake2(r2a)) begin $display("MISMATCH n2_pk2"); errs = errs + 1; end

      // n = 4
      Bit#(32) r4a = 32'h44332211;
      Bit#(32) r4b = 32'h08060402;
      Bit#(64) r4w = 64'h8877665544332211;
      if (sym4.selGenWith(idx) != cnc4.selGenWith(idx)) begin $display("MISMATCH n4_gen"); errs = errs + 1; end
      if (sym4.selReplicate(8'h5C, idx) != cnc4.selReplicate(8'h5C, idx)) begin $display("MISMATCH n4_rep"); errs = errs + 1; end
      if (sym4.selMap(r4a, idx) != cnc4.selMap(r4a, idx)) begin $display("MISMATCH n4_map"); errs = errs + 1; end
      if (sym4.selReverse(r4a, idx) != cnc4.selReverse(r4a, idx)) begin $display("MISMATCH n4_rev"); errs = errs + 1; end
      if (sym4.selZipWith(r4a, r4b, idx) != cnc4.selZipWith(r4a, r4b, idx)) begin $display("MISMATCH n4_zip"); errs = errs + 1; end
      if (sym4.selRotate(r4a, idx) != cnc4.selRotate(r4a, idx)) begin $display("MISMATCH n4_rot"); errs = errs + 1; end
      if (sym4.selRotateR(r4a, idx) != cnc4.selRotateR(r4a, idx)) begin $display("MISMATCH n4_rotR"); errs = errs + 1; end
      if (sym4.selShift0(r4a, 8'h99, idx) != cnc4.selShift0(r4a, 8'h99, idx)) begin $display("MISMATCH n4_sh0"); errs = errs + 1; end
      if (sym4.selShiftN(r4a, 8'h99, idx) != cnc4.selShiftN(r4a, 8'h99, idx)) begin $display("MISMATCH n4_shN"); errs = errs + 1; end
      if (sym4.selCons(r4a, 8'hAA, idx) != cnc4.selCons(r4a, 8'hAA, idx)) begin $display("MISMATCH n4_cons"); errs = errs + 1; end
      if (sym4.selAppend(r4a, 16'hBEEF, idx) != cnc4.selAppend(r4a, 16'hBEEF, idx)) begin $display("MISMATCH n4_app"); errs = errs + 1; end
      if (sym4.selConcat(r4w, idx) != cnc4.selConcat(r4w, idx)) begin $display("MISMATCH n4_cat"); errs = errs + 1; end
      if (sym4.selTranspose(r4w, zeroExtend(trRow), idx) != cnc4.selTranspose(r4w, zeroExtend(trRow), idx)) begin $display("MISMATCH n4_tr"); errs = errs + 1; end
      if (sym4.selUpdate(r4a, 2, 8'h7E, idx) != cnc4.selUpdate(r4a, 2, 8'h7E, idx)) begin $display("MISMATCH n4_upd"); errs = errs + 1; end
      if (sym4.zeroRowTransLen != cnc4.zeroRowTransLen) begin $display("MISMATCH n4_ztr"); errs = errs + 1; end
      if (sym4.packRoundTrip(r4a) != cnc4.packRoundTrip(r4a)) begin $display("MISMATCH n4_prt"); errs = errs + 1; end
      if (sym4.packRevRev(r4a) != cnc4.packRevRev(r4a)) begin $display("MISMATCH n4_prr"); errs = errs + 1; end
      if (sSym4.selTake2(r4a, idx) != sCnc4.selTake2(r4a, idx)) begin $display("MISMATCH n4_take"); errs = errs + 1; end
      if (sSym4.selDrop1(r4a, idx) != sCnc4.selDrop1(r4a, idx)) begin $display("MISMATCH n4_drop"); errs = errs + 1; end
      if (sSym4.selTakeAt1(r4a, idx) != sCnc4.selTakeAt1(r4a, idx)) begin $display("MISMATCH n4_tkat"); errs = errs + 1; end
      if (sSym4.selTail(r4a, idx) != sCnc4.selTail(r4a, idx)) begin $display("MISMATCH n4_tail"); errs = errs + 1; end
      if (sSym4.selInit(r4a, idx) != sCnc4.selInit(r4a, idx)) begin $display("MISMATCH n4_init"); errs = errs + 1; end
      if (sSym4.getHead(r4a) != sCnc4.getHead(r4a)) begin $display("MISMATCH n4_head"); errs = errs + 1; end
      if (sSym4.getLast(r4a) != sCnc4.getLast(r4a)) begin $display("MISMATCH n4_last"); errs = errs + 1; end
      if (sSym4.packTake2(r4a) != sCnc4.packTake2(r4a)) begin $display("MISMATCH n4_pk2"); errs = errs + 1; end

      mismatches <= mismatches + errs;
      if (trRow == 0)
         trRow <= 1;
      else begin
         trRow <= 0;
         idx <= idx + 1;
      end
   endrule

   rule done (idx == 8);
      $display("spec_equiv_mismatches=%0d", mismatches);
      $finish(0);
   endrule
endmodule
