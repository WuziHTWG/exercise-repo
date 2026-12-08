package pr1.files

import upickle.default.*
import scala.xml.*
import scala.util.{Failure, Try}

case class Student(studentId: Int, name: String, program: String) derives ReadWriter

case class Course(title: String, professor: String, ects: Int, students: List[Student])
    derives ReadWriter

val luke    = Student(12345, "Luke Skywalker", "AIN")
val mace    = Student(23456, "Mace Windu", "AIN")
val obiwan  = Student(34567, "Obi-Wan Kenobi", "KIB")
val quigon  = Student(45678, "Qui-Gon Jinn", "KIB")

val pt1 = Course("Lightsaber 101", "Yoda", 6, List(luke, mace, obiwan, quigon))

// --- Stubs: write a placeholder with os-lib, read returns Failure (program keeps running) ---

object Csv:
  def write(students: List[Student], file: os.Path): Unit =
    val header = "studentId,name,program"

    val rows = students.map { student =>
      s"${student.studentId},${student.name},${student.program}"
    }

    val csvContent = (header :: rows).mkString("\n")
    os.write.over(file, csvContent, createFolders = true)

  def read(file: os.Path): Try[List[Student]] =
    Try {
        val list = os.read(file).split("\n").toList.tail
        list.map(f => f.split(",").toList).map(f => Student(f(0).toInt, f(1), f(2)))
    }
    
object Yaml:
  def write(course: Course, file: os.Path): Unit =
   val students = course.students.map { s =>
      s"""
        - studentId: ${s.studentId}
          name: "${s.name}"
          program: "${s.program}"
      """
    }.mkString

    val yaml =
      s"""title: "${course.title}"
         |professor: "${course.professor}"
         |ects: ${course.ects}
         |students:
         |$students
         |""".stripMargin

    os.write.over(file, yaml, createFolders = true)

  def read(file: os.Path): Try[Course] =
    Try {
        val lines = os.read.lines(file)

        val title = lines(0).split(": ", 2)(1).replace("\"", "")
        val professor = lines(1).split(": ", 2)(1).replace("\"", "")
        val ects = lines(2).split(": ", 2)(1).toInt

        val students = lines.drop(4).filter(_.trim.startsWith("- studentId:")).map { line =>
          val id = line.trim.stripPrefix("- studentId: ").toInt
          val index = lines.indexOf(line)

          val name = lines(index + 1).trim.stripPrefix("name: ").replace("\"", "")
          val program = lines(index + 2).trim.stripPrefix("program: ").replace("\"", "")

          Student(id, name, program)
        }.toList
        Course(title, professor, ects, students)  
    }

object Xml:
  def write(course: Course, file: os.Path): Unit =
    def escaped(value: String): String = scala.xml.Utility.escape(value)
    val students = course.students.map { s =>
      s"""
        <student>
            <studentId>${s.studentId}</studentId>
            <name>${escaped(s.name)}</name>
            <program>${escaped(s.program)}</program>
        </student>"""
        }.mkString
    val xml =
      s"""<course><title>${escaped(course.title)}</title><professor>${escaped(course.professor)}</professor><ects>${course.ects}</ects><students>$students</students></course>"""
    os.write.over(file, xml, createFolders = true)

  def read(file: os.Path): Try[Course] =
    Try {
      val xml = XML.loadString(os.read(file))
      val students = (xml \ "students" \ "student").map { s =>
        Student(
          (s \ "studentId").text.trim.toInt,
          (s \ "name").text.trim,
          (s \ "program").text.trim
        )
      }.toList
      Course(
        (xml \ "title").text.trim,
        (xml \ "professor").text.trim,
        (xml \ "ects").text.trim.toInt,
        students
      )
    }
// --- JSON: real, with uPickle ------------------------------------------------

object Json:
  def write(course: Course, file: os.Path): Unit =
    os.write.over(file, upickle.default.write(course, indent = 2), createFolders = true)

  def read(file: os.Path): Try[Course] =
    Try(upickle.default.read[Course](os.read(file)))

@main def lecture19(): Unit =
  val data = os.pwd / "scalasource" / "aufg19" / "data"

  Csv.write(pt1.students, data / "students.csv")
  Json.write(pt1, data / "course.json")
  Yaml.write(pt1, data / "course.yaml")
  Xml.write(pt1, data / "course.xml")
  println(os.list(data).filter(os.isFile).map(_.last).sorted.mkString(", "))

  println(Csv.read(data / "students.csv"))
  println(Json.read(data / "course.json"))
  println(Yaml.read(data / "course.yaml"))
  println(Xml.read(data / "course.xml"))

  println(s"JSON round trip ok: ${Json.read(data / "course.json").toOption.contains(pt1)}")
  println(s"CSV round trip ok: ${Csv.read(data / "students.csv").toOption.contains(pt1.students)}")
  println(s"Yaml round trip ok: ${Yaml.read(data / "course.yaml").toOption.contains(pt1)}")
  println(s"XML round trip ok: ${Xml.read(data / "course.xml").toOption.contains(pt1)}")

  val broken = data / "broken"
  os.write.over(broken / "course.json", """{"title": "Lightsaber 101", "ects": "six"}""",
                createFolders = true)
  println(Json.read(broken / "course.json"))

  for file <- os.list(data).filter(os.isFile).sortBy(_.last) do
    val result = file.ext match
      case "csv"  => Csv.read(file).map(students => s"${students.size} students")
      case "json" => Json.read(file).map(course => s"course ${course.title}")
      case "yaml" => Yaml.read(file).map(course => s"course ${course.title}")
      case "xml"  => Xml.read(file).map(course => s"course ${course.title}")
      case other  => Failure(IllegalArgumentException(s"unknown format: $other"))
    result.fold(
      err => println(s"${file.last}: FAILED (${err.getMessage})"),
      ok  => println(s"${file.last}: $ok"))