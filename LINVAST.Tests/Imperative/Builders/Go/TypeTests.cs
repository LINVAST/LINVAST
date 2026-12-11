using System.Linq;
using LINVAST.Imperative.Builders.Go;
using LINVAST.Imperative.Nodes;
using LINVAST.Nodes;
using NUnit.Framework;

namespace LINVAST.Tests.Imperative.Builders.Go
{
    internal sealed class TypeTests
    {
        [TestCase("[]int", "int32[]")]
        [TestCase("[][]int", "int32[][]")]
        [TestCase("[3]int", "int32[3]")]
        [TestCase("[2][3]int", "int32[2][3]")]
        [TestCase("[][3]int", "int32[][3]")]
        [TestCase("[3][]int", "int32[3][]")]
        [TestCase("[N+1]int", "int32[N+1]")]
        [TestCase("[]([]int)", "int32[][]")]
        [TestCase("[]pkg.Value", "pkg.Value[]")]
        [TestCase("[]*int", "int32*[]")]
        [TestCase("*[]int", "int32[]*")]
        [TestCase("map[string][]int", "map[string]int32[]")]
        [TestCase("[]map[string]int", "(map[string]int32)[]")]
        [TestCase("chan []int", "chan int32[]")]
        [TestCase("chan<- []int", "chan<- int32[]")]
        [TestCase("<-chan []int", "<-chan int32[]")]
        [TestCase("[]chan int", "(chan int32)[]")]
        [TestCase("func([]int) []int", "(int32[]) -> int32[]")]
        [TestCase("func(...[]int)", "(...int32[]) -> void")]
        [TestCase("[]func([]int) []int", "((int32[]) -> int32[])[]")]
        [TestCase("int8", "int8")]
        [TestCase("int16", "int16")]
        [TestCase("int32", "int32")]
        [TestCase("int64", "int64")]
        [TestCase("uint8", "uint8")]
        [TestCase("uint16", "uint16")]
        [TestCase("uint32", "uint32")]
        [TestCase("uint64", "uint64")]
        [TestCase("float32", "float32")]
        [TestCase("float64", "float64")]
        [TestCase("rune", "int32")]
        [TestCase("any", "object")]
        [TestCase("interface{}", "object")]
        [TestCase("Widget", "Widget")]
        [TestCase("pkg.int32", "pkg.int32")]
        public void TypeNameTest(string source, string expected)
        {
            var type = new GoASTBuilder().BuildFromSource(source, p => p.type_()).As<TypeNameNode>();
            Assert.That(type.TypeName, Is.EqualTo(expected));
        }

        [TestCase("[]int{1, 2}", "int32[]")]
        [TestCase("[2]int{1, 2}", "int32[2]")]
        [TestCase("[...]int{1, 2}", "int32[...]")]
        [TestCase("[][2]int{{1, 2}}", "int32[][2]")]
        [TestCase("[]int(xs)", "int32[]")]
        public void LiteralAndConversionTypeTest(string source, string expected)
        {
            var expression = new GoASTBuilder().BuildFromSource(source, p => p.expression()).As<ConsExprNode>();
            Assert.That(expression.Identifier, Is.EqualTo(expected));
        }

        [TestCase("make([]int, 3)", "int32[]")]
        [TestCase("new([3]int)", "int32[3]")]
        [TestCase("make(map[string][]int)", "map[string]int32[]")]
        public void AllocationTypeTest(string source, string expected)
        {
            var call = new GoASTBuilder().BuildFromSource(source, p => p.expression()).As<FuncCallExprNode>();
            Assert.That(call.Arguments!.Expressions.First().As<IdNode>().Identifier, Is.EqualTo(expected));
        }

        [Test]
        public void DeclarationAndSignatureTest()
        {
            var declaration = new GoASTBuilder().BuildFromSource("var values []int", p => p.declaration()).As<DeclStatNode>();
            Assert.That(declaration.Specifiers.TypeName, Is.EqualTo("int32[]"));

            var alias = new GoASTBuilder().BuildFromSource("type Values = []int", p => p.declaration()).As<DeclStatNode>();
            Assert.That(alias.Specifiers.TypeName, Is.EqualTo("int32[]"));

            var function = new GoASTBuilder().BuildFromSource("func values(input []int) ([]int, error) {}", p => p.functionDecl()).As<FuncNode>();
            Assert.That(function.ReturnTypeName, Is.EqualTo("(int32[], error)"));
            Assert.That(function.Parameters!.Single().Specifiers.TypeName, Is.EqualTo("int32[]"));
        }

        [TestCase("struct { Values []int; }")]
        [TestCase("interface { Values([]int) []int; }")]
        public void AggregateMembersNormalizeNestedTypesTest(string source)
        {
            var type = new GoASTBuilder().BuildFromSource(source, p => p.type_()).As<TypeNameNode>();
            Assert.That(type.TypeName, Does.Contain("int32[]"));
            Assert.That(type.TypeName, Does.Not.Contain("[]int"));
        }
    }
}
