
import spire.algebra.AdditiveGroup
import mod.*
object cypher:
    def encrypt(msg: String, k: Mod26)(using group: AdditiveGroup[Mod26]): String =
        msg.map{
            case c if c.isUpper => 
                val x = Mod26(c - 'A')
                ('A' + group.plus(x, k).value).toChar
            case c if c.isLower =>
                val x = Mod26(c- 'a')
                ('a' + group.plus(x, k).value).toChar
            case c => c  }
        
    def decrypt(msg: String, k: Mod26)(using group: AdditiveGroup[Mod26]): String = 
        msg.map{
            case c if c.isUpper => 
                val x = Mod26(c- 'A')
                ('A' + group.plus(x, group.negate(k)).value).toChar
            case c if c.isLower =>
                val x = Mod26(c- 'a')
                ('a' + group.plus(x, group.negate(k)).value).toChar
            case c => c  }
