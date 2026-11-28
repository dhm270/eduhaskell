package eduhaskell

import org.sufrin.scalalr._
import org.sufrin.utility._
import LRParser._

import eduhaskell.syntax._
import eduhaskell.types._

import eduhaskell.TypeChecker
import eduhaskell.Scanner._

object TypeTests {
    def parse(code: String): TREE = {
        val input = SourceTextCursor(code)
        val scanner = makeScanner(input)

        val parser = LRParser.Pull[Token](Components)(scanner.sourceLocation)
        
        parser.run(scanner.next).asInstanceOf[INSTRUCTED].instruction.asInstanceOf[TREE]
    }

    def toType(code: String): Type = {
        val parsed = parse(s"f :: ${code}")
        Type.syntaxToType(parsed.asInstanceOf[TypeDef].rhs) match {
            case Right(t) => t
        }
    }
}

class TypeCheckerUnificationTests extends munit.FunSuite {
    def assertUnification(t1: Type, t2: Type, exp: Type): Unit = {
        val unification = TypeChecker.unify(t1, t2)
        unification match {
            case Right((t, s)) => assert(t == exp)
            case _ => assert(false)
        }
    }

    def assertUnificationFails(t1: Type, t2: Type): Unit = {
        val unification = TypeChecker.unify(t1, t2)
        unification match {
            case Left(_) => assert(true)
            case _ => assert(false)
        }
    }

    test("Unify a and a") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("a")
        val exp = TypeTests.toType("a")
        assertUnification(t1, t2, exp)
    }

    test("Unify a and b") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("b")
        val exp = TypeTests.toType("a")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify a and a -> b") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("a -> b")
        assertUnificationFails(t1, t2)
    }

    test("Unify a -> b and a -> b") {
        val t1 = TypeTests.toType("a -> b")
        val t2 = TypeTests.toType("a -> b")
        val exp = TypeTests.toType("a -> b")
        assertUnification(t1, t2, exp)
    }

    test("Unify a -> a and b -> c") {
        val t1 = TypeTests.toType("a -> a")
        val t2 = TypeTests.toType("b -> c")
        val exp = TypeTests.toType("b -> b")
        assertUnification(t1, t2, exp)
    }

    test("Unify a -> b -> b and (c -> c) -> d") {
        val t1 = TypeTests.toType("a -> b -> b")
        val t2 = TypeTests.toType("(c -> c) -> d")
        val exp = TypeTests.toType("(c -> c) -> (b -> b)")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify a -> a -> a and b -> b") {
        val t1 = TypeTests.toType("a -> a -> a")
        val t2 = TypeTests.toType("b -> b")
        assertUnificationFails(t1, t2)
    }

    test("Unify a -> c -> c and (b -> d) -> a") {
        val t1 = TypeTests.toType("a -> c -> c")
        val t2 = TypeTests.toType("(b -> d) -> a")
        val exp = TypeTests.toType("(b -> b) -> b -> b")
        assertUnification(t1, t2, exp)
    }

    test("Unify a -> b -> a and c -> c -> d") {
        val t1 = TypeTests.toType("a -> b -> a")
        val t2 = TypeTests.toType("c -> c -> d")
        val exp = TypeTests.toType("c -> c -> c")
        assertUnification(t1, t2, exp)
    }

    test("Unify (a -> b) -> a and c -> d -> d") {
        val t1 = TypeTests.toType("(a -> b) -> a")
        val t2 = TypeTests.toType("c -> d -> d")
        val exp = TypeTests.toType("((d -> d) -> b) -> d -> d")
        assertUnification(t1, t2, exp)
    }

    test("Unify ((a -> b) -> c) -> a -> c and (d -> e) -> (f -> f) -> g") {
        val t1 = TypeTests.toType("((a -> b) -> c) -> a -> c")
        val t2 = TypeTests.toType("(d -> e) -> (f -> f) -> g")
        val exp = TypeTests.toType("(((f -> f) -> b) -> c) -> (f -> f) -> c")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify a and a -> b") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("a -> b")
        assertUnificationFails(t1, t2)
    }

    test("Fail to unify a -> b and b -> a -> c") {
        val t1 = TypeTests.toType("a -> b")
        val t2 = TypeTests.toType("b -> a -> c")
        assertUnificationFails(t1, t2)
    }

    test("Fail to unify (a -> b) -> a and c -> c") {
        val t1 = TypeTests.toType("(a -> b) -> a")
        val t2 = TypeTests.toType("c -> c")
        assertUnificationFails(t1, t2)
    }

    test("Fail to unify a -> b -> a and (c -> c) -> b") {
        val t1 = TypeTests.toType("a -> b -> a")
        val t2 = TypeTests.toType("(c -> c) -> b")
        assertUnificationFails(t1, t2)
    }

    test("Unify (a -> b) -> (b -> c) -> c and (d -> d) -> (e -> e) -> f") {
        val t1 = TypeTests.toType("(a -> b) -> (b -> c) -> c")
        val t2 = TypeTests.toType("(d -> d) -> (e -> e) -> f")
        val exp = TypeTests.toType("(c -> c) -> (c -> c) -> c")
        assertUnification(t1, t2, exp)
    }

    test("Unify a -> Integer and Boolean -> b") {
        val t1 = TypeTests.toType("a -> Integer")
        val t2 = TypeTests.toType("Boolean -> b")
        val exp = TypeTests.toType("Boolean -> Integer")
        assertUnification(t1, t2, exp)
    }

    test("Unify a -> b -> c and Integer -> Real -> Character") {
        val t1 = TypeTests.toType("a -> b -> c")
        val t2 = TypeTests.toType("Integer -> Real -> Character")
        val exp = TypeTests.toType("Integer -> Real -> Character")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify Integer -> a and Real -> Boolean") {
        val t1 = TypeTests.toType("Integer -> a")
        val t2 = TypeTests.toType("Real -> Boolean")
        assertUnificationFails(t1, t2)
    }

    test("Fail to unify a -> a and Integer -> Boolean") {
        val t1 = TypeTests.toType("a -> a")
        val t2 = TypeTests.toType("Integer -> Boolean")
        assertUnificationFails(t1, t2)
    }

    test("Unify (a, Integer, b) and (Boolean, c, Real)") {
        val t1 = TypeTests.toType("(a, Integer, b)")
        val t2 = TypeTests.toType("(Boolean, c, Real)")
        val exp = TypeTests.toType("(Boolean, Integer, Real)")
        assertUnification(t1, t2, exp)
    }

    test("Unify (a, a, b) and (Integer, c, Boolean)") {
        val t1 = TypeTests.toType("(a, a, b)")
        val t2 = TypeTests.toType("(Integer, c, Boolean)")
        val exp = TypeTests.toType("(Integer, Integer, Boolean)")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify (a, b) and (Integer, Boolean, Character)") {
        val t1 = TypeTests.toType("(a, b)")
        val t2 = TypeTests.toType("(Integer, Boolean, Character)")
        assertUnificationFails(t1, t2)
    }

    test("Unify (a, (b, c), d) and ((Integer, Boolean), (Real, c), Character)") {
        val t1 = TypeTests.toType("(a, (b, c), d)")
        val t2 = TypeTests.toType("((Integer, Boolean), (Real, e), Character)")
        val exp = TypeTests.toType("((Integer, Boolean), (Real, c), Character)")
        assertUnification(t1, t2, exp)
    }

    test("Unify [a] and [Integer]") {
        val t1 = TypeTests.toType("[a]")
        val t2 = TypeTests.toType("[Integer]")
        val exp = TypeTests.toType("[Integer]")
        assertUnification(t1, t2, exp)
    }

    test("Unify [[a]] and [[Boolean]]") {
        val t1 = TypeTests.toType("[[a]]")
        val t2 = TypeTests.toType("[[Boolean]]")
        val exp = TypeTests.toType("[[Boolean]]")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify [Integer] and [Real]") {
        val t1 = TypeTests.toType("[Integer]")
        val t2 = TypeTests.toType("[Real]")
        assertUnificationFails(t1, t2)
    }

    test("Unify a -> [a] and [Integer] -> b") {
        val t1 = TypeTests.toType("a -> [a]")
        val t2 = TypeTests.toType("[Integer] -> b")
        val exp = TypeTests.toType("[Integer] -> [[Integer]]")
        assertUnification(t1, t2, exp)
    }

    test("Unify [(a, b)] and [(Integer, Boolean)]") {
        val t1 = TypeTests.toType("[(a, b)]")
        val t2 = TypeTests.toType("[(Integer, Boolean)]")
        val exp = TypeTests.toType("[(Integer, Boolean)]")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify [a] and (Integer, Boolean)") {
        val t1 = TypeTests.toType("[a]")
        val t2 = TypeTests.toType("(Integer, Boolean)")
        assertUnificationFails(t1, t2)
    }

    test("Unify (a, b) -> [a] and (Integer, Boolean) -> c") {
        val t1 = TypeTests.toType("(a, b) -> [a]")
        val t2 = TypeTests.toType("(Integer, Boolean) -> c")
        val exp = TypeTests.toType("(Integer, Boolean) -> [Integer]")
        assertUnification(t1, t2, exp)
    }

    test("Fail to unify a and [a]") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("[a]")
        assertUnificationFails(t1, t2)
    }

    test("Fail to unify a and (Integer, a)") {
        val t1 = TypeTests.toType("a")
        val t2 = TypeTests.toType("(Integer, a)")
        assertUnificationFails(t1, t2)
    }

    test("Unify ([a], b -> c) and (d, Integer -> [a])") {
        val t1 = TypeTests.toType("([a], b -> c)")
        val t2 = TypeTests.toType("(d, Integer -> [a])")
        val exp = TypeTests.toType("([a], Integer -> [a])")
        assertUnification(t1, t2, exp)
    }
}

class TypeCheckerTypeTests extends munit.FunSuite {
    def assertHasTypeInEnv(env: TypeEnvironment, expr: Expr, expectedType: Type): Unit = {
        val tcType = TypeChecker.getType(env, expr)
        tcType match {
            case Right(t) => {
                val t1 = Type.getSimplifiedType(t)
                val t2 = Type.getSimplifiedType(expectedType)
                assert(TypeChecker.typesEqual(t1, t2))
            }
            case Left(_) => assert(false)
        }
    }

    def assertHasType(expr: Expr, expectedType: Type): Unit = {
        assertHasTypeInEnv(TypeEnvironment.empty, expr, expectedType)
    }

    def assertUntypable(expr: Expr): Unit = {
        val tcType = TypeChecker.getType(TypeEnvironment.empty, expr)
        tcType match {
            case Right(_) => assert(false)
            case Left(_) => assert(true)
        }
    }

    test("Get type of 1") {
        val e = Num(1)
        val t = TypeTests.toType("Integer")
        assertHasType(e, t)
    }

    test("Get type of 1 + 1") {
        val e = Binop("+", Num(1), Num(1))
        val t = TypeTests.toType("Integer")
        assertHasType(e, t)
    }

    test("Get type of 1.0 * 2.0") {
        val e = Binop("*", Real(1.0), Real(2.0))
        val t = TypeTests.toType("Real")
        assertHasType(e, t)
    }

    test("Get type of 'a'") {
        val e = Quote(Quotation("'", "a", "'"))
        val t = TypeTests.toType("Character")
        assertHasType(e, t)
    }

    test("Get type of \"abc\"") {
        val e = Quote(Quotation("\"", "abc", "\""))
        val t = TypeTests.toType("[Character]")
        assertHasType(e, t)
    }

    test("Get type of (1, 2, 3)") {
        val e = Tuple(List(Num(1), Num(2), Num(3)))
        val t = TypeTests.toType("(Integer, Integer, Integer)")
        assertHasType(e, t)
    }

    test("Get type of (1, 0 == 1, 'a')") {
        val e = Tuple(List(Num(1), Binop("==", Num(0), Num(1)), Quote(Quotation("'", "a", "'"))))
        val t = TypeTests.toType("(Integer, Boolean, Character)")
        assertHasType(e, t)
    }

    test("Get type of [1, 2, 3]") {
        val e = Sequence(List(Num(1), Num(2), Num(3)))
        val t = TypeTests.toType("[Integer]")
        assertHasType(e, t)
    }

    test("Fail to type [1, 'a']") {
        val e = Sequence(List(Num(1), Quote(Quotation("'", "a", "'"))))
        assertUntypable(e)
    }

    test("Get type of if-statement") {
        val e = If(Binop("==", Num(0), Num(1)), Num(1), Num(2))
        val t = TypeTests.toType("Integer")
        assertHasType(e, t)
    }

    test("Fail to type bad if-statement 1") {
        val e = If(Num(0), Num(1), Num(2))
        assertUntypable(e)
    }

    test("Fail to type bad if-statement 2") {
        val e = If(Binop("==", Num(0), Num(1)), Num(1), Quote(Quotation("'", "a", "'")))
        assertUntypable(e)
    }

    test("Get type of where-statement") {
        val e = Where(Id("x"), List(Equation(Id("x"), Num(1))))
        val t = TypeTests.toType("Integer")
        assertHasType(e, t)
    }

    test("Get type of `compose`") {
        // compose f g x = f (g x)
        val env = TypeEnvironment.empty.withDefinition(
            Equation(
                Apply(Apply(Apply(Id("compose"), Id("f")), Id("g")), Id("x")),
                Apply(Id("f"), Apply(Id("g"), Id("x")))
            )
        )
        env match {
            case Right(env) => {
                val e = Id("compose")
                val t = TypeTests.toType("(a -> b) -> (c -> a) -> c -> b")
                assertHasTypeInEnv(env, e, t)
            }
        }
    }
}