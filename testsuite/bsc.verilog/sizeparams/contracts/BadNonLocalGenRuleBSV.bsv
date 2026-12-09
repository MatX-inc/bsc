// Joining replicated rules over a symbolic-length Vector with non-lane-local
// register writes -> G0143.
import Vector::*;

interface BadRuleIfc#(numeric type n, numeric type w);
   method Vector#(n, Bit#(w)) readAll();
endinterface

(* synthesize *)
module mkBadNonLocalGenRule(BadRuleIfc#(n, w))
   provisos (Add#(2, _n, n), Add#(1, _w, w));
   Vector#(n, Reg#(Bit#(w))) regs <- replicateM(mkReg(0));

   function Rules mkBadLane(Integer i);
      return (rules
         rule crossLane;
            regs[0] <= regs[i] + 1;
         endrule
      endrules);
   endfunction
   Vector#(n, Rules) rs = genWith(mkBadLane);
   addRules(joinRules(rs));

   method Vector#(n, Bit#(w)) readAll() = readVReg(regs);
endmodule
