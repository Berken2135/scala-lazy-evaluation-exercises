//exercise 1
  lazy val lazyFibonacci:LazyList[BigInt]=
    def fibs(a:BigInt,b:BigInt):LazyList[BigInt]=
      a #:: fibs(b,a+b)
    fibs(1,1)
//lazy methodunun anlamına bak fibs(1,1) ne işe yara ona bak

//exercise 2
sealed trait LazyTree
case object Empty extends  LazyTree
case class Node(value:Int, left:() =>LazyTree, right:()=>LazyTree) extends LazyTree
//exercise 2 part2
sealed trait LazyTree2
case object Empty2 extends LazyTree2
case class Node2(value:Int,leftExpr:()=> LazyTree2, rightExpr:() =>LazyTree2) extends LazyTree2:
  lazy val left : LazyTree2 = leftExpr()
  lazy val right: LazyTree2 = rightExpr()

//exercise 3 output should be non-prime number
// burdaki sieve e anlama geliyor
lazy val lazyPrimes:LazyList[Int]=
  def sieve(xs:LazyList[Int]):LazyList[Int]=
    xs.head #:: sieve(xs.tail.filter(_% xs.head !=0))
  sieve(LazyList.from(2))

//exercise 4
lazy val lazyFibonacciTree:LazyTree=
  def fibTree(a:Int,b:Int):LazyTree =
    Node(a, () => fibTree(b,a+b),()=>fibTree(b,a+b))
  fibTree(1,1)

//exercise 5 n-th prime
def nPrime(n:Int):Int =lazyPrimes.drop(n-1).head

//exercise 6 factorial tree
lazy val lazyFactorialTree:LazyTree=
  def fact(n:Int, acc:Int):LazyTree=
    Node(acc, () => fact(n+1, acc * (n+1)),()=>fact(n+1, acc * (n+1)))
  fact(1,1)

// exercise 7 Cartesian Product
def lazyCartesianProduct[A,B](xs:LazyList[A],ys:LazyList[B]):LazyList[(A,B)]=
  for
    x <- xs
    y <- ys
  yield(x,y)

def takeLeft(tree: LazyTree, n: Int): List[Int] =
  (tree, n) match
    case (_, n) if n <= 0        => Nil
    case (Empty, _)              => Nil
    case (Node(v, l, _), n)      => v :: takeLeft(l(), n - 1)


@main
def main(): Unit =
  println("Exercise 1: lazyFibonacci")
  println(lazyFibonacci.take(10).toList)    // ilk 10 Fibonacci
  println("10th Fibonacci (index 9): " + lazyFibonacci(9))

  println("\nExercise 3: lazyPrimes")
  println(lazyPrimes.take(10).toList)       // ilk 10 asal
  println("10th prime: " + nPrime(10))      // Exercise 5

  println("\nExercise 6: lazyFactorialTree (left branch first 6)")
  println(takeLeft(lazyFactorialTree, 6))   // aşağıda yazacağımız helper ile

  println("\nExercise 7: lazyCartesianProduct")
  val xs = LazyList.from(1).take(3)         // 1,2,3
  val ys = LazyList.from(10).take(2)        // 10,11
  println(lazyCartesianProduct(xs, ys).take(6).toList)


