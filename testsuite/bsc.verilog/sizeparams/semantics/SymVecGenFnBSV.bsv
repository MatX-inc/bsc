// Generating-function representation of symbolic-length Vectors in
// size-parameterized synthesized modules: dynamic/static select and update,
// pure Vector combinators (genWith, genVector, replicate, map, zip/unzip,
// zipWith, reverse, cons, append, tail, init, takeAt, rotate, shiftInAt0/N,
// concat, transpose), conditional vector merge, wide (>64-bit) lanes/indices,
// and pack(unpack/reverse.reverse/map id/tail/init) cancellations.
import Vector::*;

interface SymVecGenFnIfc#(numeric type n, numeric type w, numeric type idx_w);
   method Action load(Bit#(TMul#(n, w)) raw);
   method Bit#(w) selRaw(Bit#(idx_w) idx);
   method Bit#(w) selHead();
   method Bit#(w) selLast();
   method Bit#(w) selMap(Bit#(idx_w) idx);
   method Bit#(w) selZipWith(Bit#(idx_w) idx);
   method Bit#(w) selGenVec(Bit#(idx_w) idx);
   method Bit#(w) selRev(Bit#(idx_w) idx);
   method Bit#(w) selRevRev(Bit#(idx_w) idx);
   method Bit#(w) selGenWith(Bit#(idx_w) idx);
   method Bit#(w) selReplicate(Bit#(idx_w) idx);
   method Bit#(w) selCons(Bit#(w) extra, Bit#(idx_w) idx);
   method Bit#(w) selAppendSymConc(Bit#(w) c0, Bit#(w) c1, Bit#(idx_w) idx);
   method Bit#(w) selAppendSymSym(Bit#(idx_w) idx);
   method Bit#(w) selTail(Bit#(idx_w) idx);
   method Bit#(w) selInit(Bit#(idx_w) idx);
   method Bit#(w) selRotate(Bit#(idx_w) idx);
   method Bit#(w) selRotateR(Bit#(idx_w) idx);
   method Bit#(w) selShiftIn0(Bit#(w) x, Bit#(idx_w) idx);
   method Bit#(w) selShiftInN(Bit#(w) x, Bit#(idx_w) idx);
   method Bit#(w) selDynUpd(Bit#(idx_w) uidx, Bit#(w) uval, Bit#(idx_w) ridx);
   method Bit#(w) selStaticUpd(Bit#(w) uval, Bit#(idx_w) ridx);
   method Bit#(w) selMuxVec(Bool c, Bit#(w) alt, Bit#(idx_w) idx);
   method Bit#(w) selConcat(Bit#(idx_w) idx);
   method Bit#(w) selTranspose(Bit#(idx_w) row, Bit#(idx_w) col);
   method Bit#(TMul#(n, w)) packRoundtrip();
   method Bit#(TMul#(n, w)) packRevRev();
   method Bit#(TMul#(n, w)) packMapId();
   method Bit#(TMul#(TSub#(n, 1), w)) packTail();
   method Bit#(TMul#(TSub#(n, 1), w)) packInit();
endinterface

(* synthesize *)
module mkSymVecGenFn(SymVecGenFnIfc#(n, w, idx_w))
   provisos (Add#(2, _n2, n), Add#(1, _n1, n), Add#(1, _w1, w), Add#(1, _i1, idx_w),
             Add#(TSub#(n, 1), 1, n),
             Mul#(n, w, nw), Mul#(TSub#(n, 1), w, nm1w), Mul#(2, n, n2),
             Add#(n, 2, np2), Add#(n, n, nn), Add#(1, n, np1));

   Reg#(Vector#(n, Bit#(w))) r <- mkReg(unpack(0));

   function Bit#(w) addOne(Bit#(w) x) = x + 1;
   function Bit#(w) xorWith(Bit#(w) a, Bit#(w) b) = a ^ b;
   function Bit#(w) addIdx(Bit#(w) a, Integer i) = a + fromInteger(i);
   function Bit#(w) mkLane(Integer i) = fromInteger(i * 3 + 1);
   function Bit#(w) idFn(Bit#(w) x) = x;

   method Action load(Bit#(nw) raw);
      r <= unpack(raw);
   endmethod

   method Bit#(w) selRaw(Bit#(idx_w) idx) = r[idx];
   method Bit#(w) selHead() = head(r);
   method Bit#(w) selLast() = last(r);

   method Bit#(w) selMap(Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) m = map(addOne, r);
      return m[idx];
   endmethod

   method Bit#(w) selZipWith(Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) gv = genWith(mkLane);
      Vector#(n, Bit#(w)) z = zipWith(xorWith, r, gv);
      let uz = unzip(zip(r, z));
      return tpl_2(uz)[idx];
   endmethod

   method Bit#(w) selGenVec(Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) z = zipWith(addIdx, r, genVector);
      return z[idx];
   endmethod

   method Bit#(w) selRev(Bit#(idx_w) idx) = reverse(r)[idx];
   method Bit#(w) selRevRev(Bit#(idx_w) idx) = reverse(reverse(r))[idx];
   method Bit#(w) selGenWith(Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) gv = genWith(mkLane);
      return gv[idx];
   endmethod

   method Bit#(w) selReplicate(Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) rep = replicate(7);
      return rep[idx];
   endmethod

   method Bit#(w) selCons(Bit#(w) extra, Bit#(idx_w) idx);
      Vector#(np1, Bit#(w)) c = cons(extra, r);
      return c[idx];
   endmethod

   method Bit#(w) selAppendSymConc(Bit#(w) c0, Bit#(w) c1, Bit#(idx_w) idx);
      Vector#(2, Bit#(w)) tail2 = cons(c0, cons(c1, nil));
      Vector#(np2, Bit#(w)) a = append(r, tail2);
      return a[idx];
   endmethod

   method Bit#(w) selAppendSymSym(Bit#(idx_w) idx);
      Vector#(nn, Bit#(w)) a = append(r, reverse(r));
      return a[idx];
   endmethod

   method Bit#(w) selTail(Bit#(idx_w) idx);
      Vector#(TSub#(n, 1), Bit#(w)) t = tail(r);
      return t[idx];
   endmethod

   method Bit#(w) selInit(Bit#(idx_w) idx);
      Vector#(TSub#(n, 1), Bit#(w)) it = init(r);
      return it[idx];
   endmethod

   method Bit#(w) selRotate(Bit#(idx_w) idx) = rotate(r)[idx];
   method Bit#(w) selRotateR(Bit#(idx_w) idx) = rotateR(r)[idx];
   method Bit#(w) selShiftIn0(Bit#(w) x, Bit#(idx_w) idx) = shiftInAt0(r, x)[idx];
   method Bit#(w) selShiftInN(Bit#(w) x, Bit#(idx_w) idx) = shiftInAtN(r, x)[idx];

   method Bit#(w) selDynUpd(Bit#(idx_w) uidx, Bit#(w) uval, Bit#(idx_w) ridx);
      Vector#(n, Bit#(w)) v = update(r, uidx, uval);
      return v[ridx];
   endmethod

   method Bit#(w) selStaticUpd(Bit#(w) uval, Bit#(idx_w) ridx);
      Vector#(n, Bit#(w)) v = r;
      v[1] = uval;
      return v[ridx];
   endmethod

   method Bit#(w) selMuxVec(Bool c, Bit#(w) alt, Bit#(idx_w) idx);
      Vector#(n, Bit#(w)) v = c ? r : replicate(alt);
      return v[idx];
   endmethod

   method Bit#(w) selConcat(Bit#(idx_w) idx);
      Vector#(2, Vector#(n, Bit#(w))) mat = cons(r, cons(reverse(r), nil));
      Vector#(n2, Bit#(w)) flat = concat(mat);
      return flat[idx];
   endmethod

   method Bit#(w) selTranspose(Bit#(idx_w) row, Bit#(idx_w) col);
      Vector#(2, Vector#(n, Bit#(w))) mat = cons(r, cons(map(addOne, r), nil));
      Vector#(n, Vector#(2, Bit#(w))) tr = transpose(mat);
      return tr[row][col];
   endmethod

   method Bit#(nw) packRoundtrip();
      Vector#(n, Bit#(w)) v = unpack(pack(r));
      return pack(v);
   endmethod

   method Bit#(nw) packRevRev() = pack(reverse(reverse(r)));
   method Bit#(nw) packMapId() = pack(map(idFn, r));
   method Bit#(nm1w) packTail() = pack(tail(r));
   method Bit#(nm1w) packInit() = pack(init(r));
endmodule

// Symbolic-length Vector indexed by Bit#(TLog#(n)) (formerly G0143) plus Bool
// and Tuple element types and single-element (n = 1) instantiation.
interface SymVecTLogIfc#(numeric type n);
   method Action load(Bit#(TMul#(n, 8)) raw, Bit#(n) mask);
   method Bit#(8) selByte(Bit#(TLog#(n)) i);
   method Bool selFlag(Bit#(TLog#(n)) i);
   method Bit#(n) packFlags();
endinterface

(* synthesize *)
module mkSymVecTLog(SymVecTLogIfc#(n))
   provisos (Add#(2, _n, n));
   Reg#(Vector#(n, Bit#(8))) bytes <- mkReg(unpack(0));
   Reg#(Vector#(n, Bool)) flags <- mkReg(unpack(0));

   method Action load(Bit#(TMul#(n, 8)) raw, Bit#(n) mask);
      bytes <= unpack(raw);
      flags <= unpack(mask);
   endmethod

   method Bit#(8) selByte(Bit#(TLog#(n)) i) = bytes[i];
   method Bool selFlag(Bit#(TLog#(n)) i) = flags[i];
   method Bit#(n) packFlags() = pack(reverse(reverse(flags)));
endmodule

interface SymVecSingleIfc#(numeric type n);
   method Action load(Bit#(TMul#(n, 8)) raw);
   method Bit#(8) sel(Bit#(4) i);
endinterface

(* synthesize *)
module mkSymVecSingle(SymVecSingleIfc#(n))
   provisos (Add#(1, _n, n));
   Reg#(Vector#(n, Bit#(8))) r <- mkReg(unpack(0));
   method Action load(Bit#(TMul#(n, 8)) raw);
      r <= unpack(raw);
   endmethod
   method Bit#(8) sel(Bit#(4) i) = r[i];
endmodule

(* synthesize *)
module sysSymVecGenFnBSV();
   SymVecGenFnIfc#(4, 8, 4) dut <- mkSymVecGenFn;
   SymVecGenFnIfc#(3, 70, 70) wideDut <- mkSymVecGenFn;
   SymVecTLogIfc#(4) tlogDut <- mkSymVecTLog;
   SymVecSingleIfc#(1) oneDut <- mkSymVecSingle;
   Reg#(Bit#(8)) st <- mkReg(0);

   rule step0 (st == 0);
      dut.load(32'h44_33_22_11);
      wideDut.load({70'h3_0000_0000_0000_0003, 70'h2_0000_0000_0000_0002, 70'h1_0000_0000_0000_0001});
      tlogDut.load(32'hDE_AD_BE_EF, 4'b1010);
      oneDut.load(8'h5A);
      st <= 1;
   endrule

   rule step1 (st == 1);
      $display("s1 raw0=%h head=%h last=%h map2=%h zip2=%h gv2=%h rev0=%h revrev1=%h gw3=%h rep2=%h",
         dut.selRaw(0), dut.selHead(), dut.selLast(),
         dut.selMap(2), dut.selZipWith(2), dut.selGenVec(2),
         dut.selRev(0), dut.selRevRev(1), dut.selGenWith(3), dut.selReplicate(2));
      $display("s1 cons0=%h appSC1=%h appSS2=%h tail0=%h init2=%h rot0=%h rotR0=%h sh0_0=%h shN_2=%h",
         dut.selCons(8'hAA, 0), dut.selAppendSymConc(8'hBB, 8'hCC, 1),
         dut.selAppendSymSym(2), dut.selTail(0), dut.selInit(2),
         dut.selRotate(0), dut.selRotateR(0),
         dut.selShiftIn0(8'hEE, 0), dut.selShiftInN(8'hFF, 2));
      $display("s1 dupd=%h supd=%h mux=%h concat1=%h tr20=%h",
         dut.selDynUpd(2, 8'h99, 2), dut.selStaticUpd(8'h88, 1),
         dut.selMuxVec(True, 8'h55, 2), dut.selConcat(1), dut.selTranspose(2, 0));
      $display("s1 pack=%h %h %h tail=%h init=%h",
         dut.packRoundtrip(), dut.packRevRev(), dut.packMapId(),
         dut.packTail(), dut.packInit());
      $display("s1 wide0=%h wideRev0=%h wideDupdHit=%h",
         wideDut.selRaw(0), wideDut.selRev(0),
         wideDut.selDynUpd(1, 70'h5_1234_5678_9ABC_DEF0, 1));
      $display("s1 tlog=%h flag=%b packF=%b one=%h",
         tlogDut.selByte(2), tlogDut.selFlag(1), tlogDut.packFlags(), oneDut.sel(0));
      st <= 2;
   endrule

   rule step2 (st == 2);
      $display("s2 raw3=%h cons2=%h appSC5=%h appSS4=%h rot3=%h rotR1=%h sh0_1=%h shN_3=%h",
         dut.selRaw(3), dut.selCons(8'hAA, 2),
         dut.selAppendSymConc(8'hBB, 8'hCC, 5), dut.selAppendSymSym(4),
         dut.selRotate(3), dut.selRotateR(1),
         dut.selShiftIn0(8'hEE, 1), dut.selShiftInN(8'hFF, 3));
      $display("s2 dupdMiss=%h supd2=%h muxF=%h concat4=%h tr21=%h",
         dut.selDynUpd(2, 8'h99, 1), dut.selStaticUpd(8'h88, 2),
         dut.selMuxVec(False, 8'h55, 2), dut.selConcat(4), dut.selTranspose(2, 1));
      $display("s2 wide2=%h wideDupdOob=%h tlog0=%h flag2=%b",
         wideDut.selRaw(2),
         wideDut.selDynUpd(70'h1_0000_0000_0000_0001, 70'h5_1234_5678_9ABC_DEF0, 1),
         tlogDut.selByte(0), tlogDut.selFlag(2));
      st <= 3;
   endrule

   rule step3 (st == 3);
      $display("s3 dupdOob=%h", dut.selDynUpd(9, 8'h99, 1));
      $finish(0);
   endrule
endmodule
