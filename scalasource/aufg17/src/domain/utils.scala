package domain


case class Isbn(value: String):
    require(value.matches("\\d{3}-\\d-\\d{2}-\\d{6}-\\d"), "Invalid ISBN-Format")
case class MatriculationNumber(value: Int)
case class CardId(value: String)
case class Money(cents: Long):
 def +(o: Money)= Money(cents + o.cents)
 def *(n: Int)= Money(cents * n)

enum Shelving:
 case Lending, CourseReserve, ReadingRoom