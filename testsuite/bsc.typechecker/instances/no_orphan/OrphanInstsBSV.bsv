package OrphanInstsBSV;

import OrphanClassesBSV::*;

// Each of these is an orphan instance, declared orphan, of a typeclass
// declared orphan, which is allowed

instance orphan OrphanBSV#(UInt#(n));
   function orphanBSV(x) = x == 0;
endinstance

instance orphan CoherentOrphanBSV#(UInt#(n));
   function coherentOrphanBSV(x) = x == 0;
endinstance

instance orphan OrphanCoherentBSV#(UInt#(n));
   function orphanCoherentBSV(x) = x == 0;
endinstance

instance orphan IncoherentOrphanBSV#(UInt#(n));
   function incoherentOrphanBSV(x) = x == 0;
endinstance

instance orphan OrphanIncoherentBSV#(UInt#(n));
   function orphanIncoherentBSV(x) = x == 0;
endinstance

// with provisos
instance orphan OrphanBSV#(Maybe#(a)) provisos (Eq#(a));
   function orphanBSV(x) = True;
endinstance

endpackage
