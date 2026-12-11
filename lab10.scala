// Exercise 1
trait Animal:
  def name: String

  def introduce(): Unit = {
    println("Hello, I am " + name)
  }

trait CanSwim:
  def swim(): Unit = {
    println("Swimming...")
  }

trait CanClimb:
  def climb(): Unit = {
    println("Climbing...")
  }

class Fish extends Animal, CanSwim:
  def name: String = "Fish"

class Monkey extends Animal, CanClimb:
  def name: String = "Monkey"

class Otter extends Animal, CanSwim, CanClimb:
  def name: String = "Otter"

@main
def main(): Unit = {
  val firstFish = new Fish()
  val firstMonkey = new Monkey() with CanSwim
  val firstOtter = new Otter()

  println("Exercise 1:")
  println("-------------")

  firstFish.introduce()
  firstFish.swim()

  println()

  firstMonkey.introduce()
  firstMonkey.swim()
  firstMonkey.climb()

  println()

  firstOtter.introduce()
  firstOtter.swim()
  firstOtter.climb()

  // Exercise 2
  val secondFish = new Fish()
  val thirdFish = new Fish()

  val secondMonkey = new Monkey()
  val thirdMonkey = new Monkey() with CanSwim
  val fourthMonkey = new Monkey() with CanSwim

  val secondOtter = new Otter()
  val thirdOtter = new Otter()
  val fourthOtter = new Otter()

  val listOfAnimals: List[Animal] = List(
    secondFish,
    thirdFish,
    secondMonkey,
    thirdMonkey,
    fourthMonkey,
    secondOtter,
    thirdOtter,
    fourthOtter
  )

  println("\nExercise 2:")
  println("-------------")
  for (animal <- listOfAnimals) {
    animal.introduce()

    animal match
      case swimmer: CanSwim => swimmer.swim()
      case _ => ()

    animal match
      case climber: CanClimb => climber.climb()
      case _ => ()

    println()
  }
}