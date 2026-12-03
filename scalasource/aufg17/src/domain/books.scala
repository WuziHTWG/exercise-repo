package domain

case class Book(isbn: Isbn, title: String,
 shelving: Shelving)
    

class Copy(val barcode: String, val book: Book):
    override def equals(o: Any) = o match
    case m: Copy => m.barcode == barcode
    case _ => false
    override def hashCode = barcode.hashCode
    def fee: Money = Money(2000)