using System.Linq;
using LINVAST.Imperative.Builders.Kotlin;
using LINVAST.Imperative.Nodes;
using LINVAST.Nodes;
using NUnit.Framework;

namespace LINVAST.Tests.Imperative.Builders.Kotlin
{
    internal sealed class TypeTests
    {
        private static TypeNameNode ParseType(string source)
            => new KotlinASTBuilder().BuildFromSource(source, p => p.type()).As<TypeNameNode>();

        [TestCase("Int", "int32")]
        [TestCase("Long", "int64")]
        [TestCase("Short", "int16")]
        [TestCase("Byte", "int8")]
        [TestCase("Float", "float32")]
        [TestCase("Double", "float64")]
        [TestCase("Boolean", "bool")]
        [TestCase("Char", "char")]
        [TestCase("String", "string")]
        [TestCase("Any", "object")]
        [TestCase("Unit", "void")]
        [TestCase("kotlin.Int", "int32")]
        [TestCase("kotlin.Unit", "void")]
        [TestCase("Int?", "int32?")]
        [TestCase("(Int)", "int32")]
        [TestCase("(Int)?", "int32?")]
        [TestCase("Array<Int>", "int32[]")]
        [TestCase("kotlin.Array<kotlin.Int>", "int32[]")]
        [TestCase("Array<Array<Int>>", "int32[][]")]
        [TestCase("Array<Int?>", "int32?[]")]
        [TestCase("Array<Int>?", "int32[]?")]
        [TestCase("Array<Int?>?", "int32?[]?")]
        [TestCase("Array<IntArray>", "int32[][]")]
        [TestCase("IntArray", "int32[]")]
        [TestCase("LongArray", "int64[]")]
        [TestCase("ShortArray", "int16[]")]
        [TestCase("ByteArray", "int8[]")]
        [TestCase("FloatArray", "float32[]")]
        [TestCase("DoubleArray", "float64[]")]
        [TestCase("BooleanArray", "bool[]")]
        [TestCase("CharArray", "char[]")]
        [TestCase("IntArray?", "int32[]?")]
        [TestCase("Widget", "Widget")]
        [TestCase("example.Int", "example.Int")]
        [TestCase("example.Unit", "example.Unit")]
        [TestCase("() -> Unit", "() -> void")]
        [TestCase("(Int, Array<Int>) -> Unit", "(int32, int32[]) -> void")]
        [TestCase("String.(value: Int) -> Array<Int>", "string.(value: int32) -> int32[]")]
        [TestCase("((Int) -> Unit)?", "((int32) -> void)?")]
        [TestCase("Array<() -> Unit>", "(() -> void)[]")]
        [TestCase("Array<(() -> Unit)?>", "(() -> void)?[]")]
        public void NormalizedTypeNameTest(string source, string expected)
        {
            Assert.That(ParseType(source).TypeName, Is.EqualTo(expected));
        }

        [Test]
        public void NestedTemplateArgumentsTest()
        {
            var type = ParseType("Map<String, List<Array<Int>>>");
            Assert.That(type.TypeName, Is.EqualTo("Map"));
            var arguments = type.TemplateArguments.ToArray();
            Assert.That(arguments, Has.Length.EqualTo(2));
            Assert.That(arguments[0].TypeName, Is.EqualTo("string"));
            Assert.That(arguments[1].TypeName, Is.EqualTo("List"));
            Assert.That(arguments[1].TemplateArguments.Single().TypeName, Is.EqualTo("int32[]"));
        }

        [TestCase("List<Int>?", "List?")]
        [TestCase("(List<Int>)?", "List?")]
        [TestCase("Array<List<Int>>", "List[]")]
        [TestCase("example.Array<Int>", "example.Array")]
        [TestCase("example.List<Int>", "example.List")]
        public void WrappersAndQualificationPreserveTemplateArgumentsTest(string source, string expected)
        {
            var type = ParseType(source);
            Assert.That(type.TypeName, Is.EqualTo(expected));
            Assert.That(type.TemplateArguments.Single().TypeName, Is.EqualTo("int32"));
        }

        [Test]
        public void QualifiedGenericTypesPreserveOuterArgumentsTest()
        {
            var type = ParseType("Outer<Int>.Inner<String>");
            Assert.That(type.TypeName, Is.EqualTo("Outer<int32>.Inner"));
            Assert.That(type.TemplateArguments.Single().TypeName, Is.EqualTo("string"));
        }

        [TestCase("List<*>", "*")]
        [TestCase("List<out Int>", "out int32")]
        [TestCase("List<in Int>", "in int32")]
        public void TypeProjectionTest(string source, string expected)
        {
            Assert.That(ParseType(source).TemplateArguments.Single().TypeName, Is.EqualTo(expected));
        }

        [TestCase("fun values(input: Array<Int>): Array<Int> {}", "int32[]")]
        [TestCase("fun String.values(input: Array<Int>): Array<Int> {}", "int32[]")]
        [TestCase("fun values(input: Array<Int>): Unit {}", "void")]
        [TestCase("fun values(input: Array<Int>) {}", "void")]
        public void FunctionSignatureTest(string source, string returnType)
        {
            var function = new KotlinASTBuilder().BuildFromSource(source, p => p.functionDeclaration()).As<FuncNode>();
            Assert.That(function.Identifier, Is.EqualTo("values"));
            Assert.That(function.ReturnTypeName, Is.EqualTo(returnType));
            Assert.That(function.Parameters!.Single().Specifiers.TypeName, Is.EqualTo("int32[]"));
        }

        [Test]
        public void DeclarationsPreserveGenericTypesTest()
        {
            var source = new KotlinASTBuilder().BuildFromSource(@"
                val values: List<Array<Int>>
                typealias Values = List<Array<Int>>
                fun values(input: List<Array<Int>>): List<Array<Int>> {}
                class ValuesHolder(val values: List<Array<Int>>)
            ").As<SourceNode>();
            var declarations = source.Children.ToArray();
            var function = declarations[2].As<FuncNode>();
            var constructor = declarations[3].As<ClassNode>().DeclaratorList.Declarators.Single()
                .As<TypeDeclNode>().Declarations.Single()
                .DeclaratorList.Declarators.Single().As<FuncDeclNode>();
            var types = new[] {
                declarations[0].As<DeclStatNode>().Specifiers.TypeNode,
                declarations[1].As<DeclStatNode>().Specifiers.TypeNode,
                function.Specifiers.TypeNode,
                function.Parameters!.Single().Specifiers.TypeNode,
                constructor.Parameters!.Single().Specifiers.TypeNode,
            };
            foreach (var type in types) {
                Assert.That(type.TypeName, Is.EqualTo("List"));
                Assert.That(type.TemplateArguments.Single().TypeName, Is.EqualTo("int32[]"));
            }
        }
    }
}
