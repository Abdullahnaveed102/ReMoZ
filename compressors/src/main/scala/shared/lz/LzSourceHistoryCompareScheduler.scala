/*
 * ReMoZ | shared / lz | LzSourceHistoryCompareScheduler
 *
 * Schedules ordered current/candidate byte reads for one match probe.
 * - Definitions: LzCompareSchedule, EmitLzSourceHistoryCompareScheduler.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

sealed trait LzCompareSchedule
object LzCompareSchedule {
  case object Serial extends LzCompareSchedule
  case object RetireIssue extends LzCompareSchedule
  case object ResponseHandoff extends LzCompareSchedule
  /** Same issue/retirement schedule; keep current and successor addresses in registers. */
  case object CursorHandoff extends LzCompareSchedule
}

/**
  * Schedules ordered current/candidate byte reads for one match probe.
  *
  * Storage is deliberately external: the scheduler exposes two immutable read
  * addresses and turns their returned bytes into a stallable comparison stream.
  * A mismatch or the exclusive comparison boundary terminates the probe.
  */
class LzSourceHistoryCompareScheduler(
    val useRegisteredReadBoundary: Boolean = false,
    val useSynchronousSourceRead: Boolean = false,
    val compareSchedule:LzCompareSchedule=LzCompareSchedule.Serial) extends Module {
  def this(registered:Boolean,synchronous:Boolean)=this(registered,synchronous,LzCompareSchedule.Serial)
  require(compareSchedule!=null && (compareSchedule==LzCompareSchedule.Serial || (useSynchronousSourceRead && useRegisteredReadBoundary)),
    "scheduled comparison requires paired synchronous source responses and an explicit stall boundary")
  val io = IO(new Bundle {
    val probe = Flipped(Decoupled(new LzMatchProbe))

    val currentReadAddress   = Output(UInt(32.W))
    val candidateReadAddress = Output(UInt(32.W))
    val currentReadEnable    = Output(Bool())
    val candidateReadEnable  = Output(Bool())
    val currentReadData      = Input(UInt(8.W))
    val candidateReadData    = Input(UInt(8.W))
    val currentReadValid     = Input(Bool())
    val candidateReadValid   = Input(Bool())

    val out   = Decoupled(new LzCompareBeat)
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val positionReg = RegInit(0.U(32.W))
  val candidatePositionReg = RegInit(0.U(32.W))
  val offsetReg = RegInit(0.U(32.W))
  val compareEndReg = RegInit(0.U(32.W))
  val indexReg = RegInit(0.U(32.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val currentAddress = positionReg + indexReg
  val candidateAddress = candidatePositionReg + indexReg
  val bytesEqual = io.currentReadData === io.candidateReadData
  val lastComparison = currentAddress + 1.U === compareEndReg
  val beatReg = Reg(new LzCompareBeat)
  val beatValidReg = RegInit(false.B)
  val readPendingReg = RegInit(false.B)

  io.probe.ready := !activeReg && !beatValidReg
  io.currentReadAddress := currentAddress
  io.candidateReadAddress := candidateAddress
  io.currentReadEnable := activeReg &&
    (!useSynchronousSourceRead.B || (!readPendingReg && !beatValidReg))
  io.candidateReadEnable := io.currentReadEnable

  if (useRegisteredReadBoundary) {
    io.out.valid := beatValidReg
    io.out.bits := beatReg
  } else {
    io.out.valid := activeReg
    io.out.bits.currentByte := io.currentReadData
    io.out.bits.candidateByte := io.candidateReadData
    io.out.bits.position := currentAddress
    io.out.bits.offset := offsetReg
    io.out.bits.first := indexReg === 0.U
    io.out.bits.lastComparison := lastComparison
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.probe.fire) {
    beatValidReg := false.B
    readPendingReg := false.B
    val exactOffset = io.probe.bits.position - io.probe.bits.candidatePosition
    val invalid = io.probe.bits.offset === 0.U ||
      io.probe.bits.candidatePosition >= io.probe.bits.position ||
      io.probe.bits.offset =/= exactOffset ||
      io.probe.bits.position >= io.probe.bits.compareEndExclusive

    when(invalid) {
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(io.probe.bits.offset === 0.U,
        StreamStatus.InvalidOffset, StreamStatus.ProtocolViolation)
    }.otherwise {
      activeReg := true.B
      positionReg := io.probe.bits.position
      candidatePositionReg := io.probe.bits.candidatePosition
      offsetReg := io.probe.bits.offset
      compareEndReg := io.probe.bits.compareEndExclusive
      indexReg := 0.U
    }
  }

  if(compareSchedule!=LzCompareSchedule.Serial){
    // Launch the successor only when an equal, nonterminal comparison actually
    // transfers. Never issue a speculative read across a mismatch or extent.
    val arriving=readPendingReg && io.currentReadValid && io.candidateReadValid
    val response=Wire(new LzCompareBeat)
    response.currentByte:=io.currentReadData;response.candidateByte:=io.candidateReadData
    response.position:=currentAddress;response.offset:=offsetReg
    response.first:=indexReg===0.U;response.lastComparison:=lastComparison
    val bypass=(compareSchedule==LzCompareSchedule.ResponseHandoff || compareSchedule==LzCompareSchedule.CursorHandoff).B
    io.out.valid:=beatValidReg || (bypass && arriving)
    io.out.bits:=Mux(beatValidReg,beatReg,response)
    val next=io.out.fire && io.out.bits.currentByte===io.out.bits.candidateByte && !io.out.bits.lastComparison
    io.currentReadEnable:=(activeReg && !readPendingReg && !beatValidReg) || next
    io.candidateReadEnable:=io.currentReadEnable
    io.currentReadAddress:=Mux(next,currentAddress+1.U,currentAddress)
    io.candidateReadAddress:=Mux(next,candidateAddress+1.U,candidateAddress)
    if(compareSchedule==LzCompareSchedule.CursorHandoff){
      // An already validated exclusive end makes end-1 and the first two
      // addresses exact. Consume/issue can now select a registered address
      // directly; no base+index addition lies between that choice and BRAM.
      val cur=Reg(UInt(32.W));val cand=Reg(UInt(32.W))
      val succ=Reg(UInt(32.W));val candSucc=Reg(UInt(32.W))
      val finalPos=Reg(UInt(32.W));val terminal=Reg(Bool());val first=Reg(Bool())
      when(io.probe.fire){
        cur:=io.probe.bits.position;cand:=io.probe.bits.candidatePosition
        succ:=io.probe.bits.position+1.U;candSucc:=io.probe.bits.candidatePosition+1.U
        finalPos:=io.probe.bits.compareEndExclusive-1.U
        terminal:=io.probe.bits.position===io.probe.bits.compareEndExclusive-1.U;first:=true.B
      }.elsewhen(next){
        cur:=succ;cand:=candSucc;terminal:=succ===finalPos;first:=false.B
        succ:=succ+1.U;candSucc:=candSucc+1.U
      }
      response.position:=cur;response.first:=first;response.lastComparison:=terminal
      io.currentReadAddress:=Mux(next,succ,cur);io.candidateReadAddress:=Mux(next,candSucc,cand)
    }
    when(arriving){readPendingReg:=false.B
      when(!bypass || !io.out.ready){beatReg:=response;beatValidReg:=true.B}
    }
    when(io.out.fire){beatValidReg:=false.B
      when(next){indexReg:=indexReg+1.U}.otherwise{activeReg:=false.B;indexReg:=0.U}
    }
    when(io.currentReadEnable){readPendingReg:=true.B}
    assert(!(beatValidReg && readPendingReg))
  }else if (useSynchronousSourceRead) {
    when(io.currentReadEnable && io.candidateReadEnable) {
      readPendingReg := true.B
    }

    when(readPendingReg && io.currentReadValid &&
        io.candidateReadValid && !beatValidReg) {
      beatReg.currentByte := io.currentReadData
      beatReg.candidateByte := io.candidateReadData
      beatReg.position := currentAddress
      beatReg.offset := offsetReg
      beatReg.first := indexReg === 0.U
      beatReg.lastComparison := lastComparison
      beatValidReg := true.B
      readPendingReg := false.B
    }

    when(io.out.fire) {
      val registeredBytesEqual =
        beatReg.currentByte === beatReg.candidateByte
      beatValidReg := false.B
      when(!registeredBytesEqual || beatReg.lastComparison) {
        activeReg := false.B
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  } else if (useRegisteredReadBoundary) {
    when(activeReg && !beatValidReg) {
      beatReg.currentByte := io.currentReadData
      beatReg.candidateByte := io.candidateReadData
      beatReg.position := currentAddress
      beatReg.offset := offsetReg
      beatReg.first := indexReg === 0.U
      beatReg.lastComparison := lastComparison
      beatValidReg := true.B
    }

    when(io.out.fire) {
      val registeredBytesEqual =
        beatReg.currentByte === beatReg.candidateByte
      beatValidReg := false.B
      when(!registeredBytesEqual || beatReg.lastComparison) {
        activeReg := false.B
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  } else {
    when(io.out.fire) {
      when(!bytesEqual || lastComparison) {
        activeReg := false.B
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitLzSourceHistoryCompareScheduler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzSourceHistoryCompareScheduler,
    Array("--target-dir", "build/lz_source_history_compare_scheduler")
  )
}
