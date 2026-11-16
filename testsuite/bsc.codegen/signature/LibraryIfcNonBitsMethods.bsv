import ClientServer::*;
import GetPut::*;

(* synthesize *)
module sysLibraryIfcNonBitsMethods (Client#(Integer, String));
   interface Get request;
      method ActionValue#(Integer) get;
         return 0;
      endmethod
   endinterface
   interface Put response;
      method Action put (String x);
         noAction;
      endmethod
   endinterface
endmodule

