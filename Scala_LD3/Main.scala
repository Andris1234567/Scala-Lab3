//> using scala 2.13.16
//> using options -encoding UTF-8

import scala.annotation.tailrec
import scala.concurrent.{Await, Future}
import scala.concurrent.duration._
import scala.concurrent.ExecutionContext.Implicits.global

object Main {
  // 1. uzdevums
  def fibs(ct: Int): Seq[BigInt] = {
    @tailrec
    def loop(left: Int, n1: BigInt, n2: BigInt,
             acc: List[BigInt]): List[BigInt] = {
      if (left <= 0) acc.reverse
      else {
        val x = n1 + n2
        loop(left - 1, n2, x, x :: acc)
      }
    }
    loop(ct, BigInt(0), BigInt(1), Nil)
  }

  def task1(): Unit = {
    val result = fibs(10)
    println(s"fibs(10) = ${result.mkString(", ")}")
    println(s"fibs(0) = ${fibs(0)}")
    assert(result == Seq(1, 2, 3, 5, 8, 13, 21, 34, 55, 89)
      .map(n => BigInt(n)))
    assert(fibs(0).isEmpty && fibs(-1).isEmpty)
  }

  // 2. uzdevums
  case class Address(street: String, city: String,
                     state: String, zipCode: String)
  case class Person(first: String, last: String,
                    address: Option[Address])

  def zipCodes(optPeople: Option[Seq[Option[Person]]]): Seq[String] =
    optPeople.toSeq.flatMap(people =>
      people.flatMap(personOpt =>
        personOpt.toSeq.flatMap(person =>
          person.address.toSeq.map(address => address.zipCode))))

  def task2(): Unit = {
    val p1 = Some(Person("Fred", "Bloggs", None))
    val p2 = Some(Person("Simon", "Jones",
      Some(Address("123 Main", "Fakesville", "AZ", "12345"))))
    val p3: Option[Person] = None
    val optPeople = Some(Seq(p1, p2, p3))
    val result = zipCodes(optPeople)
    println(s"Pasta indeksi: ${result.mkString(", ")}")
    assert(result == Seq("12345"))
    assert(zipCodes(None).isEmpty)
  }

  // 3. uzdevums
  def safeDiv(n: Int, d: Int) =
    if (d == 0) None else n / d

  def task3(): Unit = {
    val a = safeDiv(5, 0)
    val b = safeDiv(5, 2)
    println("Scala 2: safeDiv atgriešanas tips ir Any")
    println(s"safeDiv(5, 0) = $a")
    println(s"safeDiv(5, 2) = $b")
    assert(a == None && b == 2)
  }

  // 4. uzdevums
  def safeDivFixed(n: Int, d: Int): Option[Int] =
    if (d == 0) None else Some(n / d)

  def task4(): Unit = {
    val mapped = List(0, 1, 2).map(safeDivFixed(5, _))
    val result = mapped.flatten
    println(s"map: $mapped")
    println(s"flatten: $result")
    assert(mapped == List(None, Some(5), Some(2)))
    assert(result == List(5, 2))
    assert(safeDivFixed(0, 2).contains(0))
  }

  // 5. uzdevums
  def describeSign(n: Int): String = n match {
    case 0 => "Zero"
    case x if x > 0 => "Positive"
    case _ => "Negative"
  }

  def task5(): Unit = {
    val numbers = List(-5, 0, 7)
    numbers.foreach(n => println(s"$n -> ${describeSign(n)}"))
    assert(numbers.map(describeSign) ==
      List("Negative", "Zero", "Positive"))
  }

  // 6. uzdevums
  def asyncAnswer(): Future[String] = {
    val a = Future(1)
    val b = Future(2)
    val c = Future(3)
    val s = Future("The answer is")
    for {
      x <- a
      y <- b
      z <- c
      text <- s
    } yield s"$text ${x + y + z}"
  }

  def task6(): Unit = {
    // Await tikai konsoles programmas augstākajā līmenī.
    val result = Await.result(asyncAnswer(), 10.seconds)
    println(result)
    assert(result == "The answer is 6")
  }

  // Programmas palaišana
  def main(args: Array[String]): Unit = {
    val tasks = Vector[() => Unit](
      () => task1(), () => task2(), () => task3(),
      () => task4(), () => task5(), () => task6())
    val selected = if (args.isEmpty) (1 to 6).toList
      else args.toList.flatMap(_.toIntOption)
    require(selected.nonEmpty &&
      (args.isEmpty || selected.size == args.length) &&
      selected.forall(n => n >= 1 && n <= 6),
      "Norādi uzdevumu numurus no 1 līdz 6.")
    selected.foreach { n =>
      println(s"\n=== $n. uzdevums ===")
      tasks(n - 1)()
      println("Kļūdu nav.")
    }
  }
}
