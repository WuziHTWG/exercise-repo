

@main def main(): Unit = 
    import cypher.*
    import mod.Mod26
    val br = "\n"
    val msg1 = "HELLO SCALA"
    val crypt1 = encrypt(msg1, Mod26(3))
    val decrypt1 = decrypt(crypt1, Mod26(3))
    println(msg1 + br + crypt1 + br + decrypt1)



    val messages = List(
        "HELLO",
        "SCALA",
        "HELLO SCALA",
        "ABCXYZ"
        )

    val shifts = List(0, 1, 3, 13, 25)
    val k = 4
    for
    m <- messages
    s <- shifts
    do
    if !(decrypt(encrypt(m, Mod26(s)), Mod26(s)) == m) then println("Cypher ist kaputt")
    
