package prototype.client.live

import scala.concurrent.duration.*

import prototype.api.{Cursor, NotYetCovered}
import prototype.client.live.RefreshModel.{
  Input,
  MaxRetries,
  Outcome,
  Phase,
  State
}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `RefreshModel.step` on a tiny model: keys and values are strings, and every
  * event is in commit group 0, so delivery order is position order. A key
  * change never clears the value, so that the cases can follow it.
  */
class RefreshModelSpec extends AnyFlatSpec with Matchers:

  private type Model = State[String, String]
  private type In = Input[String, String]
  private type Out = Outcome[String, String]

  private val initial: Model = RefreshModel.initial[String, String]

  // The cursor of the event at this position
  private def at(position: Long): Cursor = Cursor(0L, position)

  // The state after these inputs, from `start`, and the outcomes on the way
  private def run(start: Model, inputs: In*): (Model, List[Out]) =
    inputs.foldLeft((start, List.empty[Out])) { case ((state, outs), input) =>
      val (next, out) =
        RefreshModel.step[String, String]((_, _) => false)(state, input)
      (next, outs ++ out)
    }

  // The stream opened on "k", answered with "v10" at position 10: idle, one
  // load done
  private val shown: Model =
    run(initial, Input.Opened("k"), Input.Loaded("k", "v10", at(10)))._1

  private def notYet(times: Int): Seq[In] = Seq.fill(times)(Input.NotYet("k"))

  "An event" should "launch a load that asks the server to cover it" in {
    val (state, outs) = run(shown, Input.EventArrived(at(11)))
    outs shouldBe List(Outcome.Load("k", at(11), 2))
    state.phase shouldBe Phase.InFlight(Some(at(11)), 0, None)
    state.loading shouldBe true
  }

  "A load from scratch" should "send no after on the first opening" in {
    val (state, outs) = run(initial, Input.Opened("k"))
    outs shouldBe List(Outcome.InitialLoad("k", None, 1))
    state.phase shouldBe Phase.InFlight(None, 0, None)
  }

  it should "end with the error, not a retry, on a 'not yet' it cannot ask again for" in {
    val (state, outs) = run(initial, Input.Opened("k"), Input.NotYet("k"))
    outs.last shouldBe Outcome.Error(1)
    state.error shouldBe Some(NotYetCovered())
    state.phase shouldBe Phase.Idle
  }

  "A reconnect" should "load from scratch with the value's cursor as after when idle" in {
    val (state, outs) = run(shown, Input.Opened("k"))
    outs.last shouldBe Outcome.InitialLoad("k", Some(at(10)), 2)
    state.phase shouldBe Phase.InFlight(Some(at(10)), 0, None)
    state.value shouldBe Some("v10")
  }

  it should "still ask for the events the running load waited for" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.NotYet("k"),
      Input.EventArrived(at(12)),
      Input.Opened("k")
    )
    outs.last shouldBe Outcome.InitialLoad("k", Some(at(12)), 4)
    state.phase shouldBe Phase.InFlight(Some(at(12)), 0, None)
  }

  "A 'not yet'" should "ask again for the same event" in {
    val (state, outs) =
      run(shown, Input.EventArrived(at(11)), Input.NotYet("k"), Input.NotYet("k"))
    outs.drop(1) shouldBe List(
      Outcome.Retry("k", at(11), 1, 2, 3),
      Outcome.Retry("k", at(11), 2, 3, 4)
    )
    state.phase shouldBe Phase.InFlight(Some(at(11)), 2, None)
    state.loading shouldBe true
  }

  it should "keep its event while newer ones arrive, noting them (no chasing the head)" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.NotYet("k"),
      Input.EventArrived(at(12)),
      Input.EventArrived(at(13)),
      Input.NotYet("k")
    )
    outs.last shouldBe Outcome.Retry("k", at(11), 2, 3, 4)
    outs.collect { case Outcome.Load(_, cursor, _) => cursor } shouldBe List(at(11))
    state.phase shouldBe Phase.InFlight(Some(at(11)), 2, Some(at(13)))
  }

  it should "give up after MaxRetries: the error, the value kept" in {
    val (state, outs) =
      run(shown, (Input.EventArrived(at(11)) +: notYet(MaxRetries + 1))*)
    outs.count {
      case Outcome.Retry(_, _, _, _, _) => true
      case _                            => false
    } shouldBe MaxRetries
    outs.last shouldBe a[Outcome.Error[?, ?]]
    state.error shouldBe Some(NotYetCovered())
    state.value shouldBe Some("v10")
    state.phase shouldBe Phase.Idle
    state.loading shouldBe false
  }

  it should "stop retrying at the cap, even with events noted, so that a stopped read model is not polled forever" in {
    val (state, outs) = run(
      shown,
      (Seq(Input.EventArrived(at(11)), Input.EventArrived(at(12))) ++
        notYet(MaxRetries + 1))*
    )
    outs.last shouldBe a[Outcome.Error[?, ?]]
    state.phase shouldBe Phase.Idle
    state.givenUpOn shouldBe Some(at(11))
    state.error shouldBe Some(NotYetCovered())
    state.value shouldBe Some("v10")
  }

  it should "ask again for the event it gave up on at the next event, not for the newest" in {
    val (state, outs) = run(
      shown,
      (Input.EventArrived(at(11)) +: notYet(MaxRetries + 1) :+
        Input.EventArrived(at(13)))*
    )
    outs.last match
      case Outcome.Load(_, after, _) => after shouldBe at(11)
      case other                     => fail(s"Not a load: $other")
    state.phase shouldBe Phase.InFlight(Some(at(11)), 0, Some(at(13)))
    state.givenUpOn shouldBe None
    state.error shouldBe Some(NotYetCovered())
  }

  "An answer" should "launch one load for the newest event noted meanwhile, not one per event" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.EventArrived(at(12)),
      Input.EventArrived(at(13)),
      Input.Loaded("k", "v11", at(11))
    )
    outs.last shouldBe Outcome.AnswerAndLaunchPending(
      Outcome.Answer(at(11), 2, "v11"),
      Outcome.Load("k", at(13), 3)
    )
    state.value shouldBe Some("v11")
    state.phase shouldBe Phase.InFlight(Some(at(13)), 0, None)
  }

  it should "launch nothing when it already covers the events noted meanwhile" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.EventArrived(at(12)),
      Input.Loaded("k", "v12", at(12))
    )
    outs.last shouldBe Outcome.Answer(at(12), 2, "v12")
    state.phase shouldBe Phase.Idle
    state.loading shouldBe false
  }

  it should "end a retry and be shown" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.NotYet("k"),
      Input.Loaded("k", "v11", at(11))
    )
    outs.last shouldBe Outcome.Answer(at(11), 3, "v11")
    state.value shouldBe Some("v11")
    state.cursor shouldBe at(11)
    state.phase shouldBe Phase.Idle
  }

  it should "not replace a newer value, but still end the load" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.Loaded("k", "v8", at(8))
    )
    outs.last shouldBe Outcome.Answer(at(8), 2, "v10")
    state.value shouldBe Some("v10")
    state.cursor shouldBe at(10)
    state.phase shouldBe Phase.Idle
  }

  "A key change" should "start over during a retry, still asking for its event, and ignore the old key's answers" in {
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(11)),
      Input.NotYet("k"),
      Input.KeyChanged("j"),
      Input.NotYet("k")
    )
    outs.last shouldBe Outcome.InitialLoad("j", Some(at(11)), 4)
    state.key shouldBe Some("j")
    state.phase shouldBe Phase.InFlight(Some(at(11)), 0, None)
  }

  it should "ask the server to cover the value kept, so that the new key's answer is shown (a period change)" in {
    // The value's cursor was raised to a covered `after` (12). Without it as
    // `after`, the new key's answer would only claim its oldest checkpoint and
    // be refused as older; with it, the server answers at 12 or above
    val (state, outs) = run(
      shown,
      Input.EventArrived(at(12)),
      Input.Loaded("k", "v12", at(12)),
      Input.KeyChanged("j"),
      Input.Loaded("j", "j12", at(12))
    )
    outs(2) shouldBe Outcome.InitialLoad("j", Some(at(12)), 3)
    state.value shouldBe Some("j12")
    state.phase shouldBe Phase.Idle
  }

  it should "send no after when it clears the value (a company change)" in {
    val (state, outs) =
      RefreshModel
        .step[String, String]((_, _) => true)(shown, Input.KeyChanged("j"))
    outs shouldBe Some(Outcome.InitialLoad("j", None, 2))
    state.value shouldBe None
  }

  "The retry delay" should "be none for an immediate ask, then double from 100 ms up to 2 s" in {
    // A jitter of 0.5 gives the delay itself
    RefreshModel.retryDelay(0, 0.5) shouldBe Duration.Zero
    (1 to 8).map(RefreshModel.retryDelay(_, 0.5).toMillis) shouldBe
      Seq(100L, 200L, 400L, 800L, 1600L, 2000L, 2000L, 2000L)
  }

  it should "be spread by the jitter, by at most 50 % either way" in {
    RefreshModel.retryDelay(1, 0.0) shouldBe 50.millis
    RefreshModel.retryDelay(1, 0.999).toMillis should be <= 150L
    RefreshModel.retryDelay(30, 0.999).toMillis should be <= 3000L
  }
