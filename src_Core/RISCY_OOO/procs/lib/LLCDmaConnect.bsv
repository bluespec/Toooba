// Copyright (c) 2017 Massachusetts Institute of Technology
// Portions Copyright (c) 2019-2020 Bluespec, Inc.

// This file is a modified version of:    RISCY_OOO/procs/lib/LLCDmaConnect.bsv
// Bluespec: this file is has many modifications.

// The original module had 3 params and had an Empty interface.
// The 2nd param was:    MemLoaderMemClient memLoader
// which issued only write-transactions (to load memory).
// The module discarded write responses, and ignored read-requests.

// Here, that module parameter is removed and, instead, the module has an
// AXI4_Slave interface, to be connected to the AXI4_Master of the
// Debug Module.  This axi4_slave accepts, processes and responds
// to both read and write transactions.

// Permission is hereby granted, free of charge, to any person
// obtaining a copy of this software and associated documentation
// files (the "Software"), to deal in the Software without
// restriction, including without limitation the rights to use, copy,
// modify, merge, publish, distribute, sublicense, and/or sell copies
// of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
// 
// The above copyright notice and this permission notice shall be
// included in all copies or substantial portions of the Software.
// 
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
// EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
// MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
// NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
// BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
// ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
// CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.

// ================================================================
// BSV library imports

import FIFOF       :: *;
import Connectable :: *;

import FShow       :: *;
import GetPut      :: *;
import Vector      :: *;
import BuildVector :: *;
import FIFO        :: *;
import Assert      :: *;

// ----------------
// BSV additional libs

import Cur_Cycle  :: *;
import Semi_FIFOF :: *;
import EdgeFIFOFs :: *;

// ================================================================
// Project imports

// ----------------
// From RISCY-OOO

import Types::*;
import ProcTypes::*;
import CacheUtils::*;
import CCTypes::*;
import L2Tlb::*;
import MemLoader::*;
import CrossBar::*;
import MemLoader::*;

// ----------------
// From Toooba

import AXI4_Types   :: *;
import Fabric_Defs  :: *;
import Semi_FIFOF   :: *;

// ================================================================

typedef struct {
    CoreId core;
    TlbMemReqId id;
    LineDataOffset dataSel;
} TlbDmaReqId deriving(Bits, Eq, FShow);

typedef union tagged {
    MemLoaderMemReqId MemLoader;
    TlbDmaReqId Tlb;
} LLCDmaReqId deriving(Bits, Eq, FShow);

// ================================================================
// Help functions for accesses to a 64-Byte Cache Line

function Addr fn_align_addr_to_line (Addr addr);
   Addr line_addr = { addr [63:6], 6'b0 };
   return line_addr;
endfunction

// ================================================================

module mkLLCDmaConnect #(
    DmaServer#(LLCDmaReqId) llc,
    // MemLoaderMemClient memLoader,    // REPLACED BY AXI4_Slave_interface
    Vector#(CoreNum, TlbMemClient) tlb
)(AXI4_Slave_IFC #(Wd_Id, Wd_Addr, Wd_Data, Wd_User)) provisos (
    Alias#(dmaRqT, DmaRq#(LLCDmaReqId))
);
    Bool verbose = False;

   Integer verbosity = 0;

   // Slave transactor for requests from Debug Module
   AXI4_Slave_Xactor_IFC #(Wd_Id, Wd_Addr, Wd_Data, Wd_User) axi4_slave_xactor <- mkAXI4_Slave_Xactor;

   // ================================================================
   // Write transactions from the external client (e.g., Debug Module)

   FIFOF #(AXI4_Wr_Addr #(Wd_Id, Wd_Addr, Wd_User)) f_wr_addrs <- mkFIFOF;

   rule rl_client_st_req;
      let wr_addr <- pop_o (axi4_slave_xactor.o_wr_addr);
      let wr_data <- pop_o (axi4_slave_xactor.o_wr_data);
      f_wr_addrs.enq (wr_addr);

      // Write exactly the bytes of this transaction
      LineDataOffset dword_in_line = getLineDataOffset (wr_addr.awaddr);
      Vector #(LineSzData, Bit #(8)) line_strb = replicate (0);
      line_strb [dword_in_line] = wr_data.wstrb;
      dmaRqT req = DmaRq {addr:   fn_align_addr_to_line (wr_addr.awaddr),
			  byteEn: unpack (pack (line_strb)),
			  data:   replicate (wr_data.wdata),
			  id:     tagged MemLoader (?)};
      llc.memReq.enq (req);

      if (verbosity >= 2)
         $display ("%0d: %m.rl_client_st_req: addr %0h data %0h strb %0h",
		   cur_cycle, wr_addr.awaddr, wr_data.wdata, wr_data.wstrb);
   endrule

   rule rl_client_st_rsp (llc.respSt.first matches tagged MemLoader .id);
      llc.respSt.deq;
      let wr_addr = f_wr_addrs.first;
      f_wr_addrs.deq;

      // Send response to external client
      AXI4_Wr_Resp #(Wd_Id, Wd_User)
      wr_resp = AXI4_Wr_Resp {bid:   wr_addr.awid,
			      bresp: axi4_resp_okay,
			      buser: ?};
      axi4_slave_xactor.i_wr_resp.enq (wr_resp);
   endrule

   // ================================================================
   // Read transactions from the external memory client (e.g., Debug Module)

   FIFOF #(AXI4_Rd_Addr #(Wd_Id, Wd_Addr, Wd_User)) f_rd_addrs <- mkFIFOF;

   rule rl_client_ld_req;
      let rd_addr <- pop_o (axi4_slave_xactor.o_rd_addr);
      f_rd_addrs.enq (rd_addr);

      dmaRqT req = DmaRq {addr:   fn_align_addr_to_line (rd_addr.araddr),
			  byteEn: replicate (False),        // all False means 'read'
			  data:   ?,
			  id:     tagged MemLoader (?)};
      llc.memReq.enq (req);
   endrule

   rule rl_client_ld_rsp (llc.respLd.first.id matches tagged MemLoader .id);
      let resp = llc.respLd.first;
      llc.respLd.deq;
      let rd_addr = f_rd_addrs.first;
      f_rd_addrs.deq;
      Bit #(64) dword = resp.data [getLineDataOffset (rd_addr.araddr)];

      // Send response to external client
      AXI4_Rd_Data #(Wd_Id, Wd_Data, Wd_User)
      rd_data = AXI4_Rd_Data {rid:   rd_addr.arid,
			      rdata: dword,
			      rresp: axi4_resp_okay,
			      rlast: True,
			      ruser: ?};
      axi4_slave_xactor.i_rd_data.enq (rd_data);

      if (verbosity >= 2)
         $display ("%0d: %m.rl_client_ld_rsp: addr %0h dword %0h", cur_cycle, rd_addr.araddr, dword);
   endrule

    // ================================================================
    // Transactions from the TLB
    // Expecting only LOAD requests from TLB
    // This section is unchanged from the original riscy-ooo module.

    // helper functions for cross bar
    function XBarDstInfo#(Bit#(0), Tuple2#(CoreId, TlbMemReq)) getTlbDst(CoreId core, TlbMemReq r);
        return XBarDstInfo {idx: 0, data: tuple2(core, r)};
    endfunction
    function Get#(TlbMemReq) tlbReqGet(TlbMemClient cli) = toGet(cli.memReq);

    // cross bar for Tlb
    FIFO#(Tuple2#(CoreId, TlbMemReq)) tlbQ <- mkFIFO;
    mkXBar(getTlbDst, map(tlbReqGet, tlb), vec(toPut(tlbQ)));

    // TLB req is for a whole data
    function dmaRqT getTlbDmaReq(CoreId c, TlbMemReq r);
        LineDataOffset dataSel = getLineDataOffset(r.addr);
        let id = TlbDmaReqId {
            core: c,
            id: r.id,
            dataSel: dataSel
        };
        return DmaRq {
            addr: r.addr,
            byteEn: replicate(False), // tlb req is always load
            data: ?,
            id: Tlb (id)
        };
    endfunction

   // Prioritize external mem client over Tlb
   (* descending_urgency = "rl_client_st_req, rl_client_ld_req, sendTlbReqToLLC" *)

    rule sendTlbReqToLLC;
        let {c, r} <- toGet(tlbQ).get;
        let req = getTlbDmaReq(c, r);
        llc.memReq.enq(req);
        if(verbose) begin
            $display("  [LLCDmaConnnect sendTlbReqToLLC] ", fshow(r), " ; ", fshow(req));
        end
    endrule

    rule sendLdRespToTlb(llc.respLd.first.id matches tagged Tlb .id);
        llc.respLd.deq;
        let resp = llc.respLd.first;
        let ld = TlbLdResp {
            data: resp.data[id.dataSel],
            id: id.id
        };
        tlb[id.core].respLd.enq(ld);
        if(verbose) begin
            $display("  [LLCDmaConnect sendLdRespToTlb] ", fshow(resp), " ; ", fshow(ld));
        end
    endrule

    rule sendStRespToTlb(llc.respSt.first matches tagged Tlb .id);
        llc.respSt.deq;
        if(verbose) begin
            $display("  [LLCDmaConnect sendStRespToTlb] ", fshow(llc.respSt.first));
        end
        doAssert(False, "No TLB st");
    endrule

    // ================================================================
    // INTERFACE

    return axi4_slave_xactor.axi_side;
endmodule
