package prototype.client.live

import scala.concurrent.duration.*

import prototype.client.live.StreamWatch.{Input, Outcome, Phase, State}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `StreamWatch.step`: each case feeds inputs with their time, in milliseconds
  * since the mount. The link counts as broken after `StreamWatch.MaxSilence`
  * (15 s) with nothing heard.
  */
class StreamWatchSpec extends AnyFlatSpec with Matchers:

  private val silence: Double = StreamWatch.MaxSilence.toMillis.toDouble

  // The state after these inputs, from `start`, and the outcomes on the way
  private def run(
      start: State,
      inputs: (Input, Double)*
  ): (State, List[Outcome]) =
    inputs.foldLeft((start, List.empty[Outcome])) {
      case ((state, outs), (input, at)) =>
        val (next, out) = StreamWatch.step(state, input, at)
        (next, outs ++ out)
    }

  // Mounted at 0, the server confirmed the stream at 100 ms
  private val opened: State =
    run(StreamWatch.initial(0), Input.StreamOpened -> 100.0)._1

  "The watchdog" should "close and wait after a silence of 15 s" in {
    val (state, outcomes) = run(opened, Input.Tick -> (100 + silence + 1))
    outcomes shouldBe List(Outcome.WaitFor(1.second, closeStream = true))
    state.phase shouldBe Phase.WaitingReopen
  }

  it should "not reopen at exactly 15 s of silence" in {
    run(opened, Input.Tick -> (100 + silence))._2 shouldBe empty
  }

  it should "count the silence from the last sign of life" in {
    val (_, early) =
      run(opened, Input.Arrived -> 10_000.0, Input.Tick -> 20_000.0)
    early shouldBe empty
    val (_, late) =
      run(
        opened,
        Input.Arrived -> 10_000.0,
        Input.Tick -> (10_000 + silence + 1)
      )
    late shouldBe List(Outcome.WaitFor(1.second, closeStream = true))
  }

  it should "not reopen at the first tick after the mount" in {
    run(StreamWatch.initial(50_000), Input.Tick -> 51_000.0)._2 shouldBe empty
  }

  it should "reopen a stream that never opens" in {
    val (state, outcomes) =
      run(StreamWatch.initial(0), Input.Tick -> (silence + 1))
    outcomes shouldBe List(Outcome.WaitFor(1.second, closeStream = true))
    state.phase shouldBe Phase.WaitingReopen
  }

  it should "start no second wait while waiting to reopen" in {
    val broken = run(opened, Input.Tick -> (100 + silence + 1))._1
    val (state, outcomes) = run(
      broken,
      Input.Tick -> (100 + silence + 300),
      Input.Tick -> (100 + silence + 600),
      Input.GaveUp -> (100 + silence + 700)
    )
    outcomes shouldBe empty
    state shouldBe broken
  }

  it should "open after the wait, with a fresh silence" in {
    val broken = run(opened, Input.Tick -> 15_200.0)._1
    val (state, outcomes) =
      run(broken, Input.WaitOver -> 16_200.0, Input.Tick -> 17_000.0)
    outcomes shouldBe List(Outcome.OpenNow)
    state.phase shouldBe Phase.WaitingOpen
    state.lastHeardMillis shouldBe 16_200.0
  }

  it should "ignore the end of a wait when not waiting" in {
    run(opened, Input.WaitOver -> 1_000.0) shouldBe (opened, Nil)
  }

  it should "wait to reopen without the silence, and without closing, when the browser gave up" in {
    val (state, outcomes) = run(opened, Input.GaveUp -> 2_000.0)
    outcomes shouldBe List(Outcome.WaitFor(1.second, closeStream = false))
    state.phase shouldBe Phase.WaitingReopen
  }

  it should "double the wait at each failed opening, up to the cap" in {
    // Each round: the browser gives up, the wait ends, a new stream opens
    val (_, outcomes) = (1 to 8).foldLeft((opened, List.empty[Outcome])) {
      case ((state, outs), round) =>
        val at = round * 100_000.0
        run(state, Input.GaveUp -> at, Input.WaitOver -> (at + 50_000)) match
          case (next, out) => (next, outs ++ out)
    }
    outcomes.collect { case Outcome.WaitFor(delay, _) => delay } shouldBe
      List(1, 2, 4, 8, 16, 32).map(_.seconds) ++
      List.fill(2)(StreamWatch.MaxReopenDelay)
  }

  it should "wait 1 s again once a stream opened" in {
    val (state, _) = run(
      opened,
      Input.GaveUp -> 1_000.0,
      Input.WaitOver -> 2_000.0,
      Input.GaveUp -> 3_000.0,
      Input.WaitOver -> 5_000.0,
      Input.StreamOpened -> 5_100.0
    )
    state.attempt shouldBe 0
    run(state, Input.GaveUp -> 6_000.0)._2 shouldBe
      List(Outcome.WaitFor(1.second, closeStream = false))
  }

  it should "reopen once when a late tick finds a long silence" in {
    // A hidden tab: one tick 40 s after the last sign of life
    val (state, outcomes) = run(opened, Input.Tick -> 40_100.0)
    outcomes shouldBe List(Outcome.WaitFor(1.second, closeStream = true))
    state.attempt shouldBe 1
  }
end StreamWatchSpec
