/*
 * Copyright 2020-2025 Typelevel
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package cats.effect

import cats.effect.unsafe.WeakBag

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

/**
 * Possible states (held in the `AtomicReference`):
 *   - `result == null, getting == false`: initial
 *   - `result == null, getting == true`: a get is waiting for the callback
 *   - `result != null`: callback result; `getting` is true if a `get` was waiting when it was
 *     published and has not since been canceled
 * 
 * Note: A `null` result is forbidden, so "initial" is always different from "result".
 *
 * `handle` is published in terms of the `suspended` atomic
 * variable in `IOFiber`
 */
private final class ContState
    extends AtomicReference[ContState.CurrentState](ContState.initial) {

  var handle: WeakBag.Handle = _

  @tailrec
  def cancelGet(): Unit = {
    val current = get()
    if (current.getting) {
      val next =
        if (current.result eq null) ContState.initial
        else current.copy(getting = false)

      if (!compareAndSet(current, next))
        cancelGet()
    }
  }
}

private object ContState {
  val initial: CurrentState = new CurrentState(null, getting = false)
  val waiting: CurrentState = new CurrentState(null, getting = true)

  final case class CurrentState(result: Either[Throwable, Any], getting: Boolean)
}
