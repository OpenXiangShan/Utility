// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// XiangShan is licensed under Mulan PSL v2.

package utility

import chisel3._
import chisel3.util._

/** A shared, nonaccumulating retry opportunity; never changes congestion state. */
class SnPrefetchRetry extends Module {
  val io = IO(new Bundle {
    val blocked = Input(Bool())
    val interval = Input(UInt(32.W))
    val pending = Input(Bool())
    val generated = Input(Bool())
    val presented = Input(Bool())
    val sent = Input(Bool())
    val sendAllowed = Output(Bool())
    val generateAllowed = Output(Bool())
    val source = Output(UInt(2.W))
    val epoch = Output(Bool())
  })
  private val waitState :: offerState :: drainState :: Nil = Enum(3)
  private val state = RegInit(waitState)
  private val timer = RegInit(0.U(32.W))
  private val quiet = RegInit(0.U(4.W))
  private val source = RegInit(0.U(2.W))
  private val epoch = RegInit(false.B)
  private val active = state =/= waitState
  assert(io.interval =/= 0.U)
  io.sendAllowed := io.blocked && active
  io.generateAllowed := io.blocked && state === offerState && !io.pending
  io.source := source
  io.epoch := epoch

  private def finish(): Unit = {
    state := waitState
    timer := 0.U
    quiet := 0.U
    source := Mux(source === 2.U, 0.U, source + 1.U)
  }
  when(!io.blocked) {
    state := waitState
    timer := 0.U
    quiet := 0.U
  }.elsewhen(io.sent) {
    // Also accounts for a pre-block request whose VALID had already been shown.
    finish()
  }.otherwise {
    switch(state) {
      is(waitState) {
        when(timer >= io.interval - 1.U) {
          state := offerState
          timer := 0.U
          epoch := !epoch
        }.otherwise { timer := timer + 1.U }
      }
      is(offerState) {
        when(io.generated) {
          state := drainState
          quiet := 0.U
        }.elsewhen(timer >= io.interval - 1.U && !io.pending && !io.presented) {
          finish()
        }.elsewhen(timer < io.interval - 1.U) { timer := timer + 1.U }
      }
      is(drainState) {
        when(io.pending || io.presented) {
          quiet := 0.U
        }.elsewhen(quiet === 7.U) {
          // Allow status/pipeline propagation before declaring a filtered attempt.
          finish()
        }.otherwise { quiet := quiet + 1.U }
      }
    }
  }
}

/** One generation claim per shared retry epoch, including delayed feedback. */
class SnPrefetchAttempt extends Module {
  val io = IO(new Bundle {
    val blocked = Input(Bool())
    val grant = Input(Bool())
    val epoch = Input(Bool())
    val accepted = Input(Bool())
    val allow = Output(Bool())
  })
  private val seen = RegInit(false.B)
  private val used = RegInit(false.B)
  private val changed = seen =/= io.epoch
  io.allow := !io.blocked || (io.grant && (!used || changed))
  when(!io.blocked || changed) { used := false.B }
  seen := io.epoch
  when(io.blocked && io.accepted) { used := true.B }
}
