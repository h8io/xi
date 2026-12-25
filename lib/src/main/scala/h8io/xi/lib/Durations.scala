package h8io.xi.lib

import _root_.cats.data.ValidatedNec
import _root_.cats.syntax.all.*
import h8io.cfg.Node
import h8io.xi.core.XiError

import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.util.Try

/** Reads a positive finite duration, written as `scala.concurrent.duration.Duration` reads it: a number and a unit. */
private[lib] object Durations {
  def apply(node: Node): ValidatedNec[XiError, FiniteDuration] =
    node match {
      case none: Node.INone[?] => XiError.Missing(none).invalidNec
      case some: Node.ISome[?] =>
        (some match {
          case scalar: Node.IScalar[?] => parse(scalar.value)
          case _ => None
        }).toValidNec(XiError.Unexpected(some, "a positive duration, such as 30s"))
    }

  private def parse(text: String): Option[FiniteDuration] =
    Try(Duration(text)).toOption.collect { case finite: FiniteDuration if finite > Duration.Zero => finite }
}
