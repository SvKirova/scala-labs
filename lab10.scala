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

  firstFish.introduce()
  firstFish.swim()

  firstMonkey.introduce()
  firstMonkey.swim()
  firstMonkey.climb()

  firstOtter.introduce()
  firstOtter.swim()
  firstOtter.climb()
}
