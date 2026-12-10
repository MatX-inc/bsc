// Regression: ragged array dynamic select/update must check in-bounds against
// the selected row rather than the merged maximum bound across all rows, and
// must not forward an out-of-range Action on a shorter or out-of-bounds row.

interface RaggedActIfc#(numeric type w);
   method Action doDyn(Bit#(w) ridx, Bit#(w) j, Bit#(w) k, Bit#(8) v);
   method Action doStatic3(Bit#(w) ridx, Bit#(w) j, Bit#(8) v);
   method Bit#(8) rd();
endinterface

(* synthesize *)
module mkRaggedAct(RaggedActIfc#(w))
   provisos (Add#(1, _w, w));
   Reg#(Bit#(8)) rg <- mkReg(0);

   method Action doDyn(Bit#(w) ridx, Bit#(w) j, Bit#(w) k, Bit#(8) v);
      Action shortRow[2];
      shortRow[0] = noAction;
      shortRow[1] = noAction;
      Action longRow[4];
      longRow[0] = noAction;
      longRow[1] = noAction;
      longRow[2] = noAction;
      longRow[3] = noAction;
      // Build a true ragged 2D Array#(Array#(Action))
      Array#(Action) ragged[2];
      ragged[0] = shortRow;
      ragged[1] = longRow;
      let row = ragged[ridx];
      row[j] = rg._write(v);
      row[k];
   endmethod

   method Action doStatic3(Bit#(w) ridx, Bit#(w) j, Bit#(8) v);
      Action shortRow[2];
      shortRow[0] = noAction;
      shortRow[1] = noAction;
      Action longRow[4];
      longRow[0] = noAction;
      longRow[1] = noAction;
      longRow[2] = noAction;
      longRow[3] = noAction;
      Array#(Action) ragged[2];
      ragged[0] = shortRow;
      ragged[1] = longRow;
      let row = ragged[ridx];
      row[j] = rg._write(v);
      row[3];
   endmethod

   method Bit#(8) rd() = rg;
endmodule

(* synthesize *)
module sysRaggedActionArrBSV(Empty);
   RaggedActIfc#(4) dut4 <- mkRaggedAct;
   RaggedActIfc#(8) dut8 <- mkRaggedAct;
   Reg#(Bit#(4)) step <- mkReg(0);

   rule run;
      case (step)
         0: begin
            // Short row (len 2), j = k = 3 (OOB): must NOT write!
            dut4.doDyn(0, 3, 3, 8'hAA);
            dut8.doDyn(0, 3, 3, 8'hAA);
         end
         1: begin
            $display("s1=%0h/%0h", dut4.rd(), dut8.rd());
            // Short row (len 2), j = k = 1 (in bounds): must write 0x11.
            dut4.doDyn(0, 1, 1, 8'h11);
            dut8.doDyn(0, 1, 1, 8'h11);
         end
         2: begin
            $display("s2=%0h/%0h", dut4.rd(), dut8.rd());
            // Long row (len 4), j = k = 3 (in bounds): must write 0x22.
            dut4.doDyn(1, 3, 3, 8'h22);
            dut8.doDyn(1, 3, 3, 8'h22);
         end
         3: begin
            $display("s3=%0h/%0h", dut4.rd(), dut8.rd());
            // Out-of-bounds outer row (ridx = 2), j = k = 0: must NOT write!
            dut4.doDyn(2, 0, 0, 8'hBB);
            dut8.doDyn(2, 0, 0, 8'hBB);
         end
         4: begin
            $display("s4=%0h/%0h", dut4.rd(), dut8.rd());
            // Static select row[3] on short row with j = 3: must NOT write!
            dut4.doStatic3(0, 3, 8'hCC);
            dut8.doStatic3(0, 3, 8'hCC);
         end
         5: begin
            $display("s5=%0h/%0h", dut4.rd(), dut8.rd());
            // Static select row[3] on long row with j = 3: must write 0x33.
            dut4.doStatic3(1, 3, 8'h33);
            dut8.doStatic3(1, 3, 8'h33);
         end
         6: begin
            $display("s6=%0h/%0h", dut4.rd(), dut8.rd());
            $finish(0);
         end
      endcase
      step <= step + 1;
   endrule
endmodule
