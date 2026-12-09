// Co-simulation test for IEEE 1364-2001 Verilog generate-for lowering and
// matching Bluesim unrolling over symbolic-length Vectors:
//   - AGenPack: zipWith, map, reverse, genWith, any/all/elem/Eq
//   - AGenReduce: fold (+)/(|)/(&)/(^), foldl, foldr, foldl1, foldr1,
//                 UInt/Int reductions, Bool (||)/(&&)
//   - AGenStateArray: RegN/RegUN/RegA via replicateM/genWithM/mapM,
//                     readVReg/writeVReg, dynamic lane write (incl. OOB & 70-bit),
//                     single-rule shift register
//   - AGenRule: lane-local joinRules over symbolic register arrays
// Tested across n = 1, 4, 5 and w = 8, 12, 70.
import Vector::*;

interface SymVecGenForIfc#(numeric type n, numeric type w);
   // AGenPack
   method Vector#(n, Bit#(w)) simdAdd(Vector#(n, Bit#(w)) a, Vector#(n, Bit#(w)) b);
   method Vector#(n, Bit#(w)) mapInc(Vector#(n, Bit#(w)) a);
   method Vector#(n, Bit#(w)) revVec(Vector#(n, Bit#(w)) a);
   method Vector#(n, Bit#(w)) genRamp(Bit#(w) base);
   method Bool anyMatch(Vector#(n, Bit#(w)) a, Bit#(w) target);
   method Bool allNonZero(Vector#(n, Bit#(w)) a);
   method Bool eqTransformed(Vector#(n, Bit#(w)) a, Vector#(n, Bit#(w)) b);

   // AGenReduce
   method Bit#(w)  redSum(Vector#(n, Bit#(w)) a);
   method Bit#(w)  redOr(Vector#(n, Bit#(w)) a);
   method Bit#(w)  redAnd(Vector#(n, Bit#(w)) a);
   method Bit#(w)  redXor(Vector#(n, Bit#(w)) a);
   method Bit#(w)  redFoldl(Bit#(w) initv, Vector#(n, Bit#(w)) a);
   method Bit#(w)  redFoldr(Bit#(w) initv, Vector#(n, Bit#(w)) a);
   method Bit#(w)  redFoldl1(Vector#(n, Bit#(w)) a);
   method Bit#(w)  redFoldr1(Vector#(n, Bit#(w)) a);
   method UInt#(w) redUSum(Vector#(n, UInt#(w)) a);
   method Int#(w)  redISum(Vector#(n, Int#(w)) a);
   method Bool     redBoolOr(Vector#(n, Bool) a);
   method Bool     redBoolAnd(Vector#(n, Bool) a);

   // AGenStateArray & AGenRule
   method Action writeAll(Vector#(n, Bit#(w)) v);
   method Action writeLane(Bit#(8) idx, Bit#(w) v);
   method Action writeLaneWide(Bit#(70) idx, Bit#(w) v);
   method Vector#(n, Bit#(w)) readAll();
   method Vector#(n, Bit#(w)) readInitRamp();
   method Action writeURegs(Vector#(n, UInt#(w)) v);
   method Vector#(n, UInt#(w)) readURegs();
   method Action writeUninit(Vector#(n, Bit#(w)) v);
   method Vector#(n, Bit#(w)) readUninit();
   method Action writeAsync(Vector#(n, Bit#(w)) v);
   method Vector#(n, Bit#(w)) readAsync();
   method Action shiftIn(Bit#(w) din);
   method Vector#(n, Bit#(w)) readShift();
   method Action loadCounters(Vector#(n, Bit#(w)) v);
   method Vector#(n, Bit#(w)) readCounters();
endinterface

(* synthesize *)
module mkSymVecGenFor(SymVecGenForIfc#(n, w))
   provisos (Add#(1, _n, n), Add#(1, _w, w));

   function UInt#(w) mkUInit(Integer i) = fromInteger(i + 1);

   Vector#(n, Reg#(Bit#(w)))  regs   <- replicateM(mkReg(0));
   Vector#(n, Reg#(Bit#(w)))  ramp   <- genWithM(compose(mkReg, fromInteger));
   Vector#(n, Reg#(UInt#(w))) uregs  <- mapM(mkReg, genWith(mkUInit));
   Vector#(n, Reg#(Bit#(w)))  uninit <- replicateM(mkRegU);
   Vector#(n, Reg#(Bit#(w)))  asyncR <- replicateM(mkRegA(0));
   Vector#(n, Reg#(Bit#(w)))  shreg  <- replicateM(mkReg(0));
   Vector#(n, Reg#(Bit#(w)))  cnts   <- replicateM(mkReg(0));

   // Lane-local per-lane rules via joinRules: decrement each lane while > 0.
   function Rules mkLaneDec(Integer i);
      return (rules
         rule decLane (cnts[i] > 0);
            cnts[i] <= cnts[i] - 1;
         endrule
      endrules);
   endfunction
   Vector#(n, Rules) laneRules = genWith(mkLaneDec);
   addRules(joinRules(laneRules));

   function Bit#(w)  add2(Bit#(w) x, Bit#(w) y)   = x + y;
   function Bit#(w)  or2(Bit#(w) x, Bit#(w) y)    = x | y;
   function Bit#(w)  and2(Bit#(w) x, Bit#(w) y)   = x & y;
   function Bit#(w)  xor2(Bit#(w) x, Bit#(w) y)   = x ^ y;
   function UInt#(w) uadd2(UInt#(w) x, UInt#(w) y) = x + y;
   function Int#(w)  iadd2(Int#(w) x, Int#(w) y)  = x + y;
   function Bool     bor2(Bool x, Bool y)         = x || y;
   function Bool     band2(Bool x, Bool y)        = x && y;
   function Bit#(w)  inc1(Bit#(w) x)              = x + 1;
   function Bool     nz(Bit#(w) x)                = (x != 0);

   method Vector#(n, Bit#(w)) simdAdd(Vector#(n, Bit#(w)) a, Vector#(n, Bit#(w)) b);
      return zipWith(add2, a, b);
   endmethod

   method Vector#(n, Bit#(w)) mapInc(Vector#(n, Bit#(w)) a);
      return map(inc1, a);
   endmethod

   method Vector#(n, Bit#(w)) revVec(Vector#(n, Bit#(w)) a);
      return reverse(a);
   endmethod

   method Vector#(n, Bit#(w)) genRamp(Bit#(w) base);
      function Bit#(w) mkElem(Integer i) = base + fromInteger(i);
      return genWith(mkElem);
   endmethod

   method Bool anyMatch(Vector#(n, Bit#(w)) a, Bit#(w) target);
      return elem(target, map(inc1, a));
   endmethod

   method Bool allNonZero(Vector#(n, Bit#(w)) a);
      return all(nz, map(inc1, a));
   endmethod

   method Bool eqTransformed(Vector#(n, Bit#(w)) a, Vector#(n, Bit#(w)) b);
      return map(inc1, a) == reverse(b);
   endmethod

   method Bit#(w)  redSum(Vector#(n, Bit#(w)) a)                  = fold(add2, a);
   method Bit#(w)  redOr(Vector#(n, Bit#(w)) a)                   = fold(or2, a);
   method Bit#(w)  redAnd(Vector#(n, Bit#(w)) a)                  = fold(and2, a);
   method Bit#(w)  redXor(Vector#(n, Bit#(w)) a)                  = fold(xor2, a);
   method Bit#(w)  redFoldl(Bit#(w) initv, Vector#(n, Bit#(w)) a) = foldl(add2, initv, a);
   method Bit#(w)  redFoldr(Bit#(w) initv, Vector#(n, Bit#(w)) a) = foldr(add2, initv, a);
   method Bit#(w)  redFoldl1(Vector#(n, Bit#(w)) a)               = foldl1(xor2, a);
   method Bit#(w)  redFoldr1(Vector#(n, Bit#(w)) a)               = foldr1(xor2, a);
   method UInt#(w) redUSum(Vector#(n, UInt#(w)) a)                = fold(uadd2, a);
   method Int#(w)  redISum(Vector#(n, Int#(w)) a)                 = fold(iadd2, a);
   method Bool     redBoolOr(Vector#(n, Bool) a)                  = fold(bor2, a);
   method Bool     redBoolAnd(Vector#(n, Bool) a)                 = fold(band2, a);

   method Action writeAll(Vector#(n, Bit#(w)) v);
      writeVReg(regs, v);
   endmethod

   method Action writeLane(Bit#(8) idx, Bit#(w) v);
      regs[idx] <= v;
   endmethod

   method Action writeLaneWide(Bit#(70) idx, Bit#(w) v);
      regs[idx] <= v;
   endmethod

   method Vector#(n, Bit#(w)) readAll() = readVReg(regs);
   method Vector#(n, Bit#(w)) readInitRamp() = readVReg(ramp);

   method Action writeURegs(Vector#(n, UInt#(w)) v) = writeVReg(uregs, v);
   method Vector#(n, UInt#(w)) readURegs() = readVReg(uregs);

   method Action writeUninit(Vector#(n, Bit#(w)) v) = writeVReg(uninit, v);
   method Vector#(n, Bit#(w)) readUninit() = readVReg(uninit);

   method Action writeAsync(Vector#(n, Bit#(w)) v) = writeVReg(asyncR, v);
   method Vector#(n, Bit#(w)) readAsync() = readVReg(asyncR);

   method Action shiftIn(Bit#(w) din);
      function Action mkStage(Integer i);
         return (action
            shreg[i] <= (i == 0 ? din : shreg[i - 1]);
         endaction);
      endfunction
      Vector#(n, Action) stages = genWith(mkStage);
      joinActions(stages);
   endmethod

   method Vector#(n, Bit#(w)) readShift() = readVReg(shreg);

   method Action loadCounters(Vector#(n, Bit#(w)) v) = writeVReg(cnts, v);
   method Vector#(n, Bit#(w)) readCounters() = readVReg(cnts);
endmodule

(* synthesize *)
module sysSymVecGenForBSV();
   SymVecGenForIfc#(1, 8)  d1  <- mkSymVecGenFor;
   SymVecGenForIfc#(4, 8)  d4  <- mkSymVecGenFor;
   SymVecGenForIfc#(5, 12) d5  <- mkSymVecGenFor;
   SymVecGenForIfc#(3, 70) d70 <- mkSymVecGenFor;

   Reg#(Bit#(8)) step <- mkReg(0);

   rule r0 (step == 0);
      Vector#(4, Bit#(8)) a4 = cons(8'h10, cons(8'h20, cons(8'h30, cons(8'h40, nil))));
      Vector#(4, Bit#(8)) b4 = cons(8'h01, cons(8'h02, cons(8'h03, cons(8'h04, nil))));
      Vector#(4, Bit#(8)) expRevInc = cons(8'h41, cons(8'h31, cons(8'h21, cons(8'h11, nil))));
      Vector#(4, UInt#(8)) u4 = cons(1, cons(2, cons(3, cons(4, nil))));
      Vector#(4, Int#(8))  i4 = cons(-2, cons(5, cons(-1, cons(10, nil))));
      Vector#(4, Bool) bv4 = cons(False, cons(True, cons(False, cons(False, nil))));
      $display("d4 simdAdd=%h mapInc=%h rev=%h ramp=%h",
               pack(d4.simdAdd(a4, b4)), pack(d4.mapInc(a4)),
               pack(d4.revVec(a4)), pack(d4.genRamp(8'h50)));
      $display("d4 predsT any=%0d all=%0d eq=%0d",
               d4.anyMatch(a4, 8'h31), d4.allNonZero(a4),
               d4.eqTransformed(a4, expRevInc));
      $display("d4 reds sum=%h or=%h and=%h xor=%h fl=%h fr=%h fl1=%h fr1=%h usum=%0d isum=%0d bor=%0d band=%0d",
               d4.redSum(a4), d4.redOr(a4), d4.redAnd(a4), d4.redXor(a4),
               d4.redFoldl(8'h05, a4), d4.redFoldr(8'h05, a4),
               d4.redFoldl1(a4), d4.redFoldr1(a4),
               d4.redUSum(u4), d4.redISum(i4),
               d4.redBoolOr(bv4), d4.redBoolAnd(bv4));
      $display("d4 init ramp=%h uregs=%h", pack(d4.readInitRamp()), pack(d4.readURegs()));
      d4.writeAll(a4);
      d4.writeURegs(u4);
      d4.writeUninit(b4);
      d4.writeAsync(a4);
      d4.shiftIn(8'hAA);
      d4.loadCounters(cons(8'd1, cons(8'd3, cons(8'd0, cons(8'd2, nil)))));
      Vector#(1, Bit#(8)) a1 = cons(8'h77, nil);
      Vector#(1, Bool) bv1 = cons(True, nil);
      $display("d1 map=%h redSum=%h redFl=%h bor=%0d band=%0d",
               pack(d1.mapInc(a1)), d1.redSum(a1), d1.redFoldl(8'h03, a1),
               d1.redBoolOr(bv1), d1.redBoolAnd(bv1));
      d1.writeAll(a1);
      d1.shiftIn(8'h55);
      d1.loadCounters(cons(8'd2, nil));
      Vector#(3, Bit#(70)) a70 = cons(70'h123456789abcdef012,
                                 cons(70'h0fedcba98765432100,
                                 cons(70'h3_0000_0000_0000_0001, nil)));
      d70.writeAll(a70);
      step <= 1;
   endrule

   rule r1 (step == 1);
      // Test False cases of predicates and all-True Bool reduction.
      Vector#(4, Bit#(8)) z4 = cons(8'h10, cons(8'hFF, cons(8'h30, cons(8'h40, nil))));
      Vector#(4, Bool) allT = replicate(True);
      $display("d4 predsF any=%0d all=%0d eq=%0d bor=%0d band=%0d",
               d4.anyMatch(z4, 8'h99), d4.allNonZero(z4),
               d4.eqTransformed(z4, z4),
               d4.redBoolOr(allT), d4.redBoolAnd(allT));
      $display("step1 d4 regs=%h uregs=%h uninit=%h async=%h shift=%h cnts=%h",
               pack(d4.readAll()), pack(d4.readURegs()),
               pack(d4.readUninit()), pack(d4.readAsync()),
               pack(d4.readShift()), pack(d4.readCounters()));
      $display("step1 d1 regs=%h shift=%h cnts=%h",
               pack(d1.readAll()), pack(d1.readShift()), pack(d1.readCounters()));
      $display("step1 d70 regs=%h", pack(d70.readAll()));
      d4.writeLane(8'd2, 8'hFE);
      d4.shiftIn(8'hBB);
      // OOB 70-bit index (low 32 bits == 0, upper bit set): must NOT write lane 0!
      d70.writeLaneWide(70'h1_0000_0000_0000_0000, 70'h3_ffff_ffff_ffff_ffff);
      step <= 2;
   endrule

   rule r2 (step == 2);
      $display("step2 d4 regs=%h shift=%h cnts=%h",
               pack(d4.readAll()), pack(d4.readShift()), pack(d4.readCounters()));
      $display("step2 d1 cnts=%h", pack(d1.readCounters()));
      $display("step2 d70 regs=%h", pack(d70.readAll()));
      d4.writeLane(8'd9, 8'h99); // OOB!
      d4.shiftIn(8'hCC);
      d70.writeLaneWide(70'd1, 70'h2_aaaa_bbbb_cccc_dddd);
      step <= 3;
   endrule

   rule r3 (step == 3);
      $display("step3 d4 regs=%h shift=%h cnts=%h",
               pack(d4.readAll()), pack(d4.readShift()), pack(d4.readCounters()));
      $display("step3 d1 cnts=%h", pack(d1.readCounters()));
      $display("step3 d70 regs=%h", pack(d70.readAll()));
      Vector#(5, Bit#(12)) a5 = cons(12'h001, cons(12'h002, cons(12'h004, cons(12'h008, cons(12'h010, nil)))));
      $display("d5 redSum=%h redOr=%h", d5.redSum(a5), d5.redOr(a5));
      step <= 4;
   endrule

   rule r4 (step == 4);
      $display("step4 d4 cnts=%h", pack(d4.readCounters()));
      $finish(0);
   endrule
endmodule
