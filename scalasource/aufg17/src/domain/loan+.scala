package domain

import java.time.LocalDate

case class Loan(copy: Copy, member: Member,
 loanDate: LocalDate, dueDate: LocalDate,
 processedBy: Librarian)

case class Reservation(isbn: Isbn, member: Member,
 date: LocalDate)

class AlreadyOnLoan(copy: Copy)
 extends IllegalStateException(copy.book.title + " is already on loan")
class NotLendable(copy: Copy, reason: String)
 extends IllegalStateException(copy.book.title + reason)
