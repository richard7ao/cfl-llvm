import scala.language.implicitConversions    
import scala.language.reflectiveCalls

 
import $file.cw02, cw02._


// Parser combinators
//    type parameter I needs to be of Seq-type
//
type IsSeq[I] = I => Seq[_]

/*
abstract class Parser[I, T](using is: I => Seq[_])  {
  def parse(in: I): Set[(T, I)]  

  def parse_all(in: I) : Set[T] =
    for ((hd, tl) <- parse(in); 
        if is(tl).isEmpty) yield hd
}
*/


abstract class Parser[I, T](using is: I => Seq[_]) {
  def parse(ts: I): Set[(T, I)]

  def parse_single(ts: I) : T = 
    parse(ts).partition(p => is(p._2).isEmpty) match {
      case (good, _) if !good.isEmpty => good.head._1
      case (_, err) => { println (s"Parse Error\n${err.minBy(p => is(p._2).length)}") ; sys.exit(-1) }
    }
}

// convenience for writing grammar rules
case class ~[+A, +B](_1: A, _2: B)

// parser combinators

// alternative parser
class AltParser[I : IsSeq, T](p: => Parser[I, T], 
                              q: => Parser[I, T]) extends Parser[I, T] {
  def parse(in: I) = p.parse(in) ++ q.parse(in)   
}

// sequence parser
class SeqParser[I : IsSeq, T, S](p: => Parser[I, T], 
                                 q: => Parser[I, S]) extends Parser[I, ~[T, S]] {
  def parse(in: I) = 
    for ((hd1, tl1) <- p.parse(in); 
         (hd2, tl2) <- q.parse(tl1)) yield (new ~(hd1, hd2), tl2)
}

// map parser
class MapParser[I : IsSeq, T, S](p: => Parser[I, T], 
                                f: T => S) extends Parser[I, S] {
  def parse(in: I) = for ((hd, tl) <- p.parse(in)) yield (f(hd), tl)
}



// more convenient syntax for parser combinators
extension [I : IsSeq, T](p: Parser[I, T]) {
  def ||(q : => Parser[I, T]) = new AltParser[I, T](p, q)
  def ~[S] (q : => Parser[I, S]) = new SeqParser[I, T, S](p, q)
  def map[S](f: => T => S) = new MapParser[I, T, S](p, f)
}

def ListParser[I, T, S](p: => Parser[I, T], q: => Parser[I, S])(using is: I => Seq[_]): Parser[I, List[T]] = {
  (p ~ q ~ ListParser(p, q)).map{ case (x:T) ~ (y:S) ~ (z:List[T]) => x :: z } ||
  (p.map[List[T]]{s => List(s)})
}

case class TokParser(tok: Token) extends Parser[List[Token], Token] {
  def parse(ts: List[Token]) = ts match {
    case t::ts if (t == tok) => Set((t, ts)) 
    case _ => Set ()
  }
}

implicit def token2tparser(t: Token) : Parser[List[Token], Token] = TokParser(t)


extension (t: Token) {
  def || (q : => Parser[List[Token], Token]) = new AltParser[List[Token], Token](t, q)
  def map[S] (f: => Token => S) = new MapParser[List[Token], Token, S](t, f)
  def ~[S](q : => Parser[List[Token], S]) = new SeqParser[List[Token], Token, S](t, q)
}

case object FNumParser extends Parser[List[Token], Double] {
  def parse(ts: List[Token]) = ts match {
    case T_OP("-") :: T_NUM(n) :: T_DOT :: T_NUM(decimal) :: ts => Set((-s"$n.$decimal".toDouble, ts))
    case T_NUM(n) :: T_DOT :: T_NUM(decimal) :: ts => Set((s"$n.$decimal".toDouble, ts))
    case T_OP("-") :: T_NUM(n) :: T_DOT ::  ts =>Set((-n.toDouble, ts))
    case T_NUM(n) :: T_DOT ::  ts =>Set((n.toDouble, ts))
    case _ => Set()
  }
}

case object NumParser extends Parser[List[Token], Int] {
  def parse(ts: List[Token]) = ts match {
    case T_OP("-") :: T_NUM(n) :: ts=> Set((-n, ts))
    case T_NUM(n)::ts => Set((n, ts)) 
    case _ => Set ()
  }
}

case object IdParser extends Parser[List[Token], String] {
  def parse(ts: List[Token]) = ts match {
    case T_ID("\'") :: T_OP(s) :: T_ID("\'") :: tail =>Set(("\'"+s+"\'", tail)) 
    case T_ID("\'") :: T_ID(s) :: T_ID("\'") :: tail =>Set(("\'"+s+"\'", tail)) 
    case T_ID("\'") :: T_NUM(s) :: T_ID("\'") :: tail =>Set(("\'"+(s.toString)+"\'", tail)) 
    case T_ID("\'") :: T_KWD(s) :: T_ID("\'") :: tail =>Set(("\'"+s+"\'", tail)) 
    case T_ID("\'") :: T_STRING(s) :: T_ID("\'") :: tail =>Set(("\'"+s+"\'", tail)) 
    case T_ID(s)::ts => Set((s, ts)) 
    case _ => Set ()
  }
}



// Abstract syntax trees for the Fun language
abstract class Exp 
abstract class BExp 
abstract class Decl 



case class Print(exp: Exp) extends Exp
case class NewLine(exp: Exp) extends Exp
case object Skip extends Exp


case class Def(name: String, args: List[(String, String)], ty: String, body: Exp) extends Decl
case class Main(e: Exp) extends Decl

case class Call(name: String, args: List[Exp]) extends Exp
case class If(a: BExp, e1: Exp, e2: Exp) extends Exp
case class Write(e: Exp) extends Exp
case class Var(s: String) extends Exp
case class Char(s: String) extends Exp
case class Num(i: Int) extends Exp
case class FNum(i: Double) extends Exp
case class ChConst(i: Int) extends Exp
case class Aop(o: String, a1: Exp, a2: Exp) extends Exp
case class Sequence(e1: Exp, e2: Exp) extends Exp
case class Bop(o: String, a1: Exp, a2: Exp) extends BExp
case class Block(statements: List[Exp]) extends Exp
case class PrintString(value: String) extends Exp





//case class Def(name: String, args: List[(String, String)], ty: String, body: Exp) extends Decl

case class Const(name: String, v: Int) extends Decl
case class FConst(name: String, x: Double) extends Decl


case object StrParser extends Parser[List[Token], String] {
  def parse(ls: List[Token]) = {
     ls match {
      case T_STRING(head) :: tail => Set((head, tail)) 
      case _ => Set()
    }
  }
}


case class Typ(i: String) extends Exp

case class Comment(b : Boolean) extends Exp
// Grammar Rules for the Fun language
// Grammar Rules for Assignments with Types

// Type parser for simple types
case object TypeParser extends Parser[List[Token], String]{
  def parse(ls: List[Token])=  ls match{
      case T_KWD("Double"):: ts => Set(("Double",ts))
      case T_KWD("Int"):: ts => Set(("Int",ts))
      case T_KWD("String"):: ts => Set(("String",ts))
      case T_KWD("Void"):: ts => Set(("Void",ts))
      case _ => Set ()
    }
  
}




// Arithmetic expressions
lazy val Exp: Parser[List[Token], Exp] = 
  (T_KWD("if") ~ BExp ~ T_KWD("then") ~ Exp ~ T_KWD("else") ~ Exp).map{ case _ ~ x ~ _ ~ y ~ _ ~ z => If(x, y, z): Exp } ||
  (M ~ T_SEMI ~ Exp).map{ case x ~ _ ~ y => Sequence(x, y): Exp } || M
lazy val M: Parser[List[Token], Exp] =
  (T_KWD("write") ~ L).map{ case _ ~ y => Write(y): Exp }||
  (T_KWD("Skip")).map{case x => Call("Skip", List())} || L
lazy val L: Parser[List[Token], Exp] = 
  (T ~ T_OP("+") ~ Exp).map{ case x ~ _ ~ z => Aop("+", x, z): Exp } ||
  (T ~ T_OP("-") ~ Exp).map{ case x ~ _ ~ z => Aop("-", x, z): Exp } || T  
lazy val T: Parser[List[Token], Exp] = 
  (F ~ T_OP("*") ~ T).map{ case x ~ _ ~ z => Aop("*", x, z): Exp } || 
  (F ~ T_OP("/") ~ T).map{ case x ~ _ ~ z => Aop("/", x, z): Exp } || 
  (F ~ T_OP("%") ~ T).map{ case x ~ _ ~ z => Aop("%", x, z): Exp } || F
lazy val F: Parser[List[Token], Exp] = 
  (IdParser ~ T_LPAREN ~ ListParser(Exp, T_COMMA) ~ T_RPAREN ~ T_SEMI).map{ case x ~ _ ~ z ~ _ ~ _=> Call(x, z): Exp } ||
  (IdParser ~ T_LPAREN ~ ListParser(Exp, T_COMMA) ~ T_RPAREN).map{ case x ~ _ ~ z ~ _ => Call(x, z): Exp } ||
  (IdParser ~ T_LPAREN  ~ T_RPAREN~ T_SEMI).map{ case x ~ _ ~ _ ~_=> Call(x, List()): Exp } ||
  (IdParser ~ T_LPAREN  ~ T_RPAREN).map{ case x ~ _ ~ _ => Call(x, List()): Exp } ||
  (T_LPAREN ~ Exp ~ T_RPAREN).map{ case _ ~ y ~ _ => y: Exp } || 
  FNumParser.map { case x => FNum(x): Exp } ||
  IdParser.map{ case x => Var(x): Exp } || 
  NumParser.map{ case x => Num(x): Exp } ||
  (T_LBRACE ~ ListParser(Exp, T_SEMI) ~ T_RBRACE).map {case _ ~ stmts ~ _ => Block(stmts): Exp}||
  TypeParser.map {case x => Typ(x):Exp} 

// boolean expressions
lazy val BExp: Parser[List[Token], BExp] = 
  (Exp ~ T_OP("==") ~ Exp).map{ case x ~ _ ~ z => Bop("==", x, z): BExp } || 
  (Exp ~ T_OP("!=") ~ Exp).map{ case x ~ _ ~ z => Bop("!=", x, z): BExp } || 
  (Exp ~ T_OP("<") ~ Exp) .map{ case x ~ _ ~ z => Bop("<",  x, z): BExp } || 
  (Exp ~ T_OP(">") ~ Exp) .map{ case x ~ _ ~ z => Bop("<",  z, x): BExp } || 
  (Exp ~ T_OP("<=") ~ Exp).map{ case x ~ _ ~ z => Bop("<=", x, z): BExp } || 
  (Exp ~ T_OP("=>") ~ Exp).map{ case x ~ _ ~ z => Bop("<=", z, x): BExp }  



//case class Def(name: String, args: List[(String, String)], ty: String, body: Exp) extends Decl
lazy val Defn: Parser[List[Token], Decl] =
  (T_KWD("val") ~ IdParser ~ T_COLON ~ T_KWD("Int") ~ T_OP("=") ~ NumParser ).map{case _ ~ name ~ _ ~ _ ~ _ ~ value  => Const(name, value): Decl} ||
  (T_KWD("val") ~ IdParser ~ T_COLON ~ T_KWD("Double") ~ T_OP("=") ~ FNumParser ).map{case _ ~ name ~ _ ~ _ ~ _ ~ value => FConst(name, value): Decl} ||
  (T_KWD("def") ~ IdParser ~ T_LPAREN ~ ListParser(IdParser ~ T_COLON ~ TypeParser, T_COMMA) ~ T_RPAREN ~  T_COLON ~ TypeParser ~ T_OP("=") ~ Exp).map{ case _ ~ x ~ _ ~ y ~ _ ~ _ ~ z ~ _ ~ w => Def(x, y.map({case a ~ b ~ c => (a, c)}).toList, z, w) : Decl} ||
  (T_KWD("def") ~ IdParser ~ T_LPAREN ~ T_RPAREN ~ T_COLON ~ TypeParser ~ T_OP("=") ~ Exp).map{case _ ~ x ~ _ ~ _ ~ _ ~ y ~ _ ~ z => Def(x, List(), y, z) : Decl }

lazy val Prog: Parser[List[Token], List[Decl]] =
  (Defn ~ T_SEMI ~ T_OP("/") ~ T_OP("/") ~ ListParser(Exp,T_COMMA) ~ T_SEMI ~ Prog).map {case x ~ _ ~ _ ~ _ ~ _ ~ _ ~ z => x :: z: List[Decl]} ||
  (Defn ~ T_SEMI ~ Prog).map {case x ~ _ ~ z => x :: z : List[Decl]} ||
  (Defn ~ T_SEMI).map {case x ~ _  => List(x): List[Decl]} ||
  (Exp.map((s) => List(Main(s)) : List[Decl])) 



// Reading tokens and Writing parse trees

// pre-2.5.0 ammonite 
// import ammonite.ops._

// post 2.5.0 ammonite
// import os._

def parse_tks(tks: List[Token]) : List[Decl] = 
  Prog.parse_single(tks)

//@doc("Parses a file.")
val temp = """
// Towers of Hanoi in Fun

def hanoi(n: Int, a: Int, b: Int, c: Int) : Void =
  if n != 0 then {
    hanoi(n - 1, a, c, b);
    print_int(a);
    print_char('-'); print_char('>'); // prints out "->"
    print_int(b);
    print_char('\n');
    hanoi(n - 1, c, b, a)
  } else skip;

hanoi(4,1,2,3)

 
"""

val sa = """

// Towers of Hanoi in Fun

def hanoi(n: Int, a: Int, b: Int, c: Int) : Void =
  if n != 0 then {
    hanoi(n - 1, a, c, b);
    print_int(a);
    print_char('-');
    print_char('>'); 
    print_int(b);
    print_char('\n');
    hanoi(n - 1, c, b, a)
  } else 1+1;

hanoi(4,1,2,3)



"""
val tks = tokenise(temp)
println(tks)
println(parse_tks(tks))


