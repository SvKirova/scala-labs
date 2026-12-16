import java.util.concurrent.atomic.AtomicInteger

// From Lab 10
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

// Exercise 1
trait CanFly:
  def fly(): Unit = {
    println("Flying...")
  }

class Bird extends Animal, CanFly:
  def name: String = "Bird"

// Exercise 2
trait Cage[+A]:
  def occupant: A

  private val visits: AtomicInteger = new AtomicInteger(0)

  def registerVisit(): Int = {
    visits.incrementAndGet()
  }

  def visitCount: Int = {
    visits.get()
  }

class AnimalCage[+A](val occupant: A) extends Cage[A]

def createCage[T <: Animal](animal: T): Cage[T] =
  new AnimalCage[T](animal)

// Exercise 3
object TrainingCounter:

  private val completed = new AtomicInteger(0)

  def increment(): Int = {
    completed.incrementAndGet()
  }

  def get: Int = {
    completed.get()
  }

trait Trainer[-A <: Animal]:
  def train(animal: A): Unit =
    println("Training " + animal.name)
    TrainingCounter.increment()

  def trainInNewThread(animal: A): Thread = {
    val thread = new Thread(() =>
      train(animal)
    )
    thread.start()
    thread
  }

class AnimalTrainer extends Trainer[Animal]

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

  val firstBird = new Bird()
  println()
  firstBird.introduce()
  firstBird.fly()

  // Exercise 2
  println("\nExercise 2:")
  println("-------------")

  val fishCage = createCage(new Fish())
  val monkeyCage = createCage(new Monkey())
  val birdCage = createCage(new Bird())

  // Covariance test
  val animalCage: Cage[Animal] = fishCage
  println(animalCage.occupant.name)

  println(s"Initial Fish visits: ${fishCage.visitCount}")
  println(s"Initial Monkey visits: ${monkeyCage.visitCount}")
  println(s"Initial Bird visits: ${birdCage.visitCount}")

  fishCage.registerVisit()
  fishCage.registerVisit()

  monkeyCage.registerVisit()

  birdCage.registerVisit()
  birdCage.registerVisit()
  birdCage.registerVisit()

  println(s"Updated Fish visits: ${fishCage.visitCount}")
  println(s"Updated Monkey visits: ${monkeyCage.visitCount}")
  println(s"Updated Bird visits: ${birdCage.visitCount}")

  println("\nExercise 3:")
  println("-------------")
  val trainer1: Trainer[Fish] = new AnimalTrainer()
  val trainer2: Trainer[Monkey] = new AnimalTrainer()
  val trainer3: Trainer[Otter] = new AnimalTrainer()
  val trainer4: Trainer[Bird] = new AnimalTrainer()
  val trainer5: Trainer[Monkey] = new AnimalTrainer()
  val trainer6: Trainer[Fish] = new AnimalTrainer()

  println("Completed trainings before: " + TrainingCounter.get)

  trainer6.train(new Fish())

  val threads = List(
    trainer1.trainInNewThread(new Fish()),
    trainer2.trainInNewThread(new Monkey()),
    trainer3.trainInNewThread(new Otter()),
    trainer4.trainInNewThread(new Bird()),
    trainer5.trainInNewThread(new Monkey())
  )

  // Waiting until all threads finish
  threads.foreach(thread => thread.join())

  println("Completed trainings after: " + TrainingCounter.get)
}