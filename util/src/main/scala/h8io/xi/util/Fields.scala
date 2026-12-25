package h8io.xi.util

import cats.data.ValidatedNec
import cats.syntax.all.*
import h8io.cfg.Node
import h8io.xi.core.XiError

/** Reads the cfg of a stage written as a map.
  *
  * core hands a builder its cfg whole and cannot tell which fields it read, so a builder that reads the map by itself
  * lets a misspelt field pass unnoticed; one that reads it through here does not.
  */
object Fields {

  /** What `read` makes of `cfg`, which has to be a map with no fields but `names`. Unknown fields are reported together
    * with the mistakes `read` finds, so that a misspelt field shows beside the missing one it causes.
    */
  def apply[A](cfg: Node.Some, names: String*)(read: Node.Map => ValidatedNec[XiError, A]): ValidatedNec[XiError, A] =
    cfg match {
      case map: Node.IMap[?] =>
        map.toList.traverse_ { field =>
          if (names.contains(field.id.key)) ().validNec[XiError]
          else XiError.Invalid(field, s"unknown field, expected ${names.mkString(" or ")}").invalidNec[Unit]
        } *> read(map)
      case _ => XiError.Unexpected(cfg, s"a map of ${names.mkString(" and ")}").invalidNec
    }
}
