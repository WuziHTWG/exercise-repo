package application

import domain.*
import java.time.LocalDate

class CirculationTests extends munit.FunSuite:
    private val today = LocalDate.of(2026, 1, 1)
    private val member = new Student(CardId("student-1"), "Student", MatriculationNumber(12345))
    private val copy = new Copy(
      "copy-1",
      Book(Isbn("123-4-56-789012-3"), "A book", Shelving.Lending)
    )
    private val librarian = new Librarian(CardId("staff-1"), "Librarian")

    private def circulationWithLoan(): Circulation =
        val circulation = new Circulation
        circulation.register(member)
        assert(circulation.lend(copy, member, today, librarian).isSuccess)
        circulation

    test("lend creates a loan with the member's due date"):
        val circulation = new Circulation
        circulation.register(member)

        val result = circulation.lend(copy, member, today, librarian)

        assertEquals(result.toOption.map(_.dueDate), Some(today.plusDays(28)))

    test("giveBack charges the copy fee for each late day and removes the loan"):
        val circulation = circulationWithLoan()

        val fee = circulation.giveBack(copy, today.plusDays(31), librarian)

        assertEquals(fee, Some(Money(6000)))
        assertEquals(circulation.giveBack(copy, today.plusDays(31), librarian), None)

    test("giveBack returns no fee when a copy is returned on its due date"):
        val circulation = circulationWithLoan()

        assertEquals(circulation.giveBack(copy, today.plusDays(28), librarian), Some(Money(0)))
