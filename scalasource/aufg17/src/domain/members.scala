package domain

trait Member:
 def id: CardId; 
 def name: String
 def loanDays: Int
    override def equals(that: Any): Boolean =
        that match
            case m: Member => m.id == id
            case _ => false
    override def hashCode = id.hashCode

class Student(val id: CardId, val name: String,
 val matNo: MatriculationNumber)  extends Member:
 def loanDays: Int = 28
class Staff(val id: CardId, val name: String)
    extends Member:
    def loanDays: Int = 90 // longer loanDays

class Librarian(id: CardId, name: String) extends Staff(id, name)