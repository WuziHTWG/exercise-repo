package mod
import spire.algebra.*
case class Mod26(value: Int)
object Mod26:
    given AdditiveGroup[Mod26] with
        def zero: Mod26 = Mod26(0)
        def negate(x: Mod26): Mod26 = Mod26((26 - x.value) % 26)
        def plus(x: Mod26, y: Mod26): Mod26 = Mod26((x.value + y.value) % 26)
