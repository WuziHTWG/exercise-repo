package application

import domain.*
import java.time.{LocalDate, Period, Duration}
import scala.collection.immutable.Queue
import scala.util.Try


trait Show[A] { def show(a: A): String } // type class

given Show[Loan] with { def show(l: Loan) = s"Loan: ${l.copy.barcode}, Member: ${l.member.name}, Due date: ${l.dueDate}"
}

class Circulation: // aggregate root
    private var members: Map[CardId, Member] = Map.empty

    private var loans: Map[String, Loan] = Map.empty

    private var reservations: Queue[Reservation] = Queue.empty
    def loanshow(l: Loan)(using x: Show[Loan]): String = 
        x.show(l)

    def register(m: Member): Unit =
        members += m.id -> m

    def findMember(id: CardId): Option[Member] =
        members.get(id)

    def lend(c: Copy, m: Member, today: LocalDate, by: Librarian): Try[Loan] = 
        Try {
            val member = findMember(m.id).getOrElse(throw new NotLendable(c, "is not lendable to non-Members"))
            if !(c.book.shelving == Shelving.Lending) then throw new NotLendable(c, "is not lendable")
            else if loans.contains(c.barcode) then throw new AlreadyOnLoan(c)
            heldFor(c) match
                case Some(queue) if queue.nonEmpty =>
                    queue.front match
                        case member if member.id != m.id =>
                            throw new NotLendable(c, "book is reserved for somebody else")
                        case member =>
                            reservations = reservations.filterNot(
                                r => r.isbn == c.book.isbn && r.member.id == m.id
                            )
                case _ => ()
            val dueDate = today.plus(Period.ofDays(m.loanDays))
            val loan = new Loan(c, m, today, dueDate, by)
            loans += c.barcode -> loan
            println(loanshow(loan)) 
            loan
        }
    def reserve(isbn: Isbn, m: Member, today: LocalDate): Reservation = 
        val reservation = Reservation(isbn, m, today)
        if members.contains(m.id) && !reservations.contains(reservation) then
            reservations = reservations.enqueue(reservation)
        reservation

    def giveBack(c: Copy, returned: LocalDate, by: Librarian): Option[Money] =// fee
        if loans.contains(c.barcode) then 
            val loan = loans(c.barcode) 
            loans -= c.barcode
            val missedDays =
              Duration.between(loan.dueDate.atStartOfDay, returned.atStartOfDay).toDays.toInt
            if missedDays > 0 then Some(loan.copy.fee * missedDays.toInt)
            else Some(Money(0))

        else None

    def heldFor(c: Copy): Option[Queue[Member]] = 
        Some(reservations.filter(_.isbn == c.book.isbn).map(_.member))
