package net.kurobako.bonsai.testing

import scala.concurrent.duration.Duration

object Timeout {

  /** `bound`, or no bound while scoverage instruments the code under test, which slows it by as much as the load of the
    * machine decides.
    */
  def apply(bound: Duration): Duration = if (sys.props.contains("bonsai.coverage")) Duration.Inf else bound
}
