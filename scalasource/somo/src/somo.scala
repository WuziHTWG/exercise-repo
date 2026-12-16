@main def main():Unit =
    import scala.io.StdIn.readLine, scala.util.matching.Regex
    val input: String = readLine()
    val datePattern: Regex = "(([0-1][0-9])|2[0-4])(:| )[0-5][0-9](:| )([0-5][0-9]|60)".r
    println(datePattern.matches(input))