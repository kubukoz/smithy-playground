package playground.smithyutil

import smithy4s.Hints
import smithy4s.schema.EnumTag
import smithy4s.schema.EnumValue

object EnumValues {

  /** Builds a total function resolving any enum value to its EnumValue metadata. Open enums'
    * unknown values (not present in `values`) are synthesized from the tag, using the raw value as
    * the name.
    */
  def total[E](
    tag: EnumTag[E],
    values: List[EnumValue[E]],
  ): E => EnumValue[E] =
    tag match {
      case EnumTag.StringEnum(value, _) =>
        val byString = values.map(v => v.stringValue -> v).toMap

        e => {
          val s = value(e)
          byString.getOrElse(s, EnumValue(s, -1, e, s, Hints.empty))
        }

      case EnumTag.IntEnum(value, _) =>
        val byInt = values.map(v => v.intValue -> v).toMap

        e => {
          val i = value(e)
          byInt.getOrElse(i, EnumValue(i.toString, i, e, i.toString, Hints.empty))
        }
    }

}
