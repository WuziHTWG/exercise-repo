import application.*
import domain.*
import java.time.LocalDate
import scala.util.Failure
import scala.util.Success



@main def main(): Unit =  

    val circ = new Circulation


    val book1 = Book(Isbn("182-3-34-123456-3"),"This is a Book about Books", Shelving.Lending)
    val book2 = Book(Isbn("192-3-34-123456-3"),"This is a Book about Books 2", Shelving.CourseReserve)
    val copy1= Copy("I|II", book1 )
    val copy2 = Copy("||||", book1)
    val copy3 = Copy("|I||", book2)
    val librarian = Librarian(CardId("asikbhd"),"Serious Librarian")

    val ada = Student(CardId("1234"), "Ada Lovelace", MatriculationNumber(1234))
    val guenther = Student(CardId("12345"), "Günni Günther Günthersen", MatriculationNumber(12345))
    circ.register(ada)
    circ.register(guenther)
    circ.lend(copy1, ada, LocalDate.now(),librarian)
    circ.reserve(copy2.book.isbn, ada, LocalDate.now())
    circ.lend(copy2, guenther, LocalDate.now, librarian) match
        case Failure(exception) =>
            println(exception.getMessage)
            circ.reserve(copy2.book.isbn, guenther, LocalDate.now())
        case Success(value) => ()
    println((circ.heldFor(copy2)).get.map(_.name))
    

