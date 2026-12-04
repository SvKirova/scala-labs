// Exercise 1
sealed trait Shape:
  def area: Double

  def description: String = "This is a shape"

trait Colorable:
  var color: Option[String] = None

  def setColor(c: String): Unit = {
    color = Some(c)
  }

  def coloredDescription: String = {
    color match
      case Some(c) => s"The color of this shape is: $c"
      case None => "This shape has no color"
  }

trait Scalable:
  def scale(factor: Double): Unit

class Circle(private var radius: Double) extends Shape, Scalable, Colorable:
  protected def diameter: Double = {
    radius * 2
  }

  def area: Double = {
    math.Pi * radius * radius
  }

  override def description: String = {
    f"This is a circle with radius $radius%.2f"
  }

  def scale(factor: Double): Unit = {
    radius = factor * radius
  }

class Rectangle(private var width: Double, private var height: Double) extends Shape, Scalable, Colorable:
  protected def perimeter: Double = {
    2 * (width + height)
  }

  def area: Double = {
    width * height
  }

  override def description: String = {
    f"This is a rectangle with $width%.2f width and $height%.2f height"
  }

  def scale(factor: Double): Unit = {
    width = factor * width
    height = factor * height
  }

class Triangle(var base: Double, var height: Double) extends Shape, Scalable:
  def area: Double = {
    (base * height) / 2
  }

  override def description: String = {
    f"This is a triangle with $base%.2f base and $height%.2f height"
  }

  def scale(factor: Double): Unit = {
    base = factor * base
    height = factor * height
  }

def describeShapes(shapes: List[Shape]): Unit = {
  @annotation.tailrec
  def loop(remaining: List[Shape]): Unit = {
    remaining match
      case Nil => ()
      case head :: tail => 
        println(head.description)
        println(f"The area of this shape is: ${head.area}%.2f")
        head match
          case c: Colorable => println(c.coloredDescription)
          case _ => ()
        println()
        loop(tail)
  }

  loop(shapes)
}

// Exercise 2
def countTriangles(shapes: List[Shape]): Int = {
  @annotation.tailrec
  def loop(remaining: List[Shape], count: Int): Int = {
    remaining match
      case Nil => count
      case head :: tail => 
        head match
          case _: Triangle => loop(tail, count + 1)
          case _ => loop(tail, count)
  }

  loop(shapes, 0)
}

// Exercise 3
def scaledAreas(shapes: List[Shape], factor: Double): List[Double] = {
  @annotation.tailrec
  def loop(remaining: List[Shape], areas: List[Double]): List[Double] = {
    remaining match
      case Nil => areas
      case head :: tail =>
        head match
          case s: Scalable =>
            s.scale(factor)
            loop(tail, areas :+ s.area)
          case _ =>
            loop(tail, areas)
  }

  loop(shapes, List())
}

@main
def main(): Unit = {
  val firstCircle: Circle = new Circle(5)
  firstCircle.setColor("Red")

  val secondCircle: Circle = new Circle(5.75)

  val firstRectangle: Rectangle = new Rectangle(3, 5)
  val secondRectangle: Rectangle = new Rectangle(3.5, 5.75)
  secondRectangle.setColor("Blue")

  val firstTriangle: Triangle = new Triangle(4, 3)
  val secondTriangle: Triangle = new Triangle(4.5, 3.75)
  val thirdTriangle: Triangle = new Triangle(8, 4)

  val firstListOfShapes: List[Shape] =
    List(firstCircle, firstRectangle, firstTriangle, secondTriangle, thirdTriangle)
  val secondListOfShapes: List[Shape] = List(secondCircle, secondRectangle)
  val thirdListOfShapes: List[Shape] = List(firstCircle, secondRectangle, thirdTriangle)
  
  describeShapes(firstListOfShapes)
  describeShapes(secondListOfShapes)
  describeShapes(thirdListOfShapes)

  // If there is an empty list, nothing is printed on the console
  describeShapes(List())

  println(s"The number of triangles in the first list is: ${countTriangles(firstListOfShapes)}")
  println(s"The number of triangles in the second list is: ${countTriangles(secondListOfShapes)}")
  println(s"The number of triangles in the third list is: ${countTriangles(thirdListOfShapes)}")
  println(s"The number of triangles in an empty list is: ${countTriangles(List())}")

  println("\nBefore scaling:")
  println(firstCircle.description)
  println(f"The area of the circle is: ${firstCircle.area}%.2f")
  println(firstRectangle.description)
  println(f"The area of the rectangle is: ${firstRectangle.area}%.2f")
  println(firstTriangle.description)
  println(f"The area of the triangle is: ${firstTriangle.area}%.2f")

  firstCircle.scale(2)
  firstRectangle.scale(3.5)
  firstTriangle.scale(4.75)

  println("\nAfter scaling:")
  println(firstCircle.description)
  println(f"The area of the circle after scaling is: ${firstCircle.area}%.2f")
  println(firstRectangle.description)
  println(f"The area of the rectangle after scaling is: ${firstRectangle.area}%.2f")
  println(firstTriangle.description)
  println(f"The area of the triangle after scaling is: ${firstTriangle.area}%.2f")

  val thirdCircle: Circle = new Circle(5)
  val thirdRectangle: Rectangle = new Rectangle(4,6)
  val fourthTriangle: Triangle = new Triangle(4, 5)
  val fourthListOfShapes = List(thirdCircle, thirdRectangle, fourthTriangle)
  println(s"The areas of the shapes from the fourth list after scaling are: ${scaledAreas(fourthListOfShapes, 5)}")
}

