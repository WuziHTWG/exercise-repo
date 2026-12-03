import cypher.*
import mod.Mod26
import spire.algebra.AdditiveGroup
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets

class CypherTests extends munit.FunSuite:
    test("encrypt shifts uppercase and lowercase letters and preserves other characters"):
        assertEquals(encrypt("AZaz! 09", Mod26(3)), "DCdc! 09")

    test("decrypt shifts uppercase and lowercase letters back and preserves other characters"):
        assertEquals(decrypt("DCdc! 09", Mod26(3)), "AZaz! 09")

    test("encrypt and decrypt support empty messages and a zero shift"):
        assertEquals(encrypt("", Mod26(3)), "")
        assertEquals(decrypt("", Mod26(3)), "")
        assertEquals(encrypt("AbZ!", Mod26(0)), "AbZ!")
        assertEquals(decrypt("AbZ!", Mod26(0)), "AbZ!")

    test("Mod26 additive group implements zero, modular addition, and negation"):
        val group = summon[AdditiveGroup[Mod26]]

        assertEquals(group.zero, Mod26(0))
        assertEquals(group.plus(Mod26(25), Mod26(3)), Mod26(2))
        assertEquals(group.negate(Mod26(3)), Mod26(23))
        assertEquals(group.negate(Mod26(0)), Mod26(0))

    test("main prints the example and completes the round-trip checks"):
        val output = new ByteArrayOutputStream()

        Console.withOut(output) {
            main()
        }

        val lineSeparator = System.lineSeparator()
        val expected = "HELLO SCALA\nKHOOR VFDOD\nHELLO SCALA" + lineSeparator
        assertEquals(output.toString(StandardCharsets.UTF_8.name()), expected)
