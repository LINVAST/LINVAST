// LINVAST - Language-INVariant AST library
// Copyright (C) 2026 Ivan Ristović
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.


﻿using System.Linq;
using LINVAST.Imperative.Builders.Go;
using LINVAST.Imperative.Nodes;
using LINVAST.Imperative.Nodes.Common;
using LINVAST.Nodes;
using LINVAST.Tests.Imperative.Builders.Common;
using NUnit.Framework;

namespace LINVAST.Tests.Imperative.Builders.Go
{
    internal sealed class FunctionTests : FunctionTestsBase
    {
        [Test]
        public void NoParametersDefinitionTest()
        {
            this.AssertFunctionSignature(
                "\nfunc f() int { }",
                2,
                "f",
                "int32",
                isVariadic: false,
                AccessModifiers.Unspecified
            );
        }

        [Test]
        public void SingleParameterDefinitionTest()
        {
            this.AssertFunctionSignature("\n\n\nfunc f(x int) { }", 4, "f", @params: ("int32", "x"));
        }

        [Test]
        public void MultipleParametersDefinitionTest()
        {
            this.AssertFunctionSignature(
                @"func f(x int, y float64, z float32, t Point) { }", 1, "f",
                @params: new[] { ("int32", "x"), ("float64", "y"), ("float32", "z"), ("Point", "t") }
            );
        }

        [Test]
        public void SimpleDefinitionTest()
        {
            FuncNode f = this.AssertFunctionSignature(@"
                func f(x int) uint { 
                    return x;
                }",
                2, "f", "uint32", @params: ("int32", "x")
            );
            Assert.That(f.Definition, Is.Not.Null);
            Assert.That(f.Definition!.Children.Single(), Is.InstanceOf<JumpStatNode>());
        }

        [Test]
        public void ComplexDefinitionTest()
        {
            FuncNode f = this.AssertFunctionSignature(@"
                func f(x ...uint32) float32 {
                    var z int = 4
                    return 3.0;
                }",
                2, "f", "float32", isVariadic: true, @params: ("uint32", "x")
            );
            Assert.That(f.IsVariadic, Is.True);
            Assert.That(f.Definition, Is.Not.Null);
            Assert.That(f.Definition!.Children, Has.Exactly(2).Items);
            Assert.That(f.ParametersNode, Is.Not.Null);
            Assert.That(f.IsVariadic);
        }

        [Test]
        public void MultipleResultDefinitionTest()
        {
            FuncNode f = this.AssertFunctionSignature(
                "func f() (int, string) { return 1, \"ok\" }",
                1,
                "f",
                "(int32, string)"
            );

            JumpStatNode ret = f.Definition!.Children.Single().As<JumpStatNode>();
            Assert.That(ret.ReturnExpr, Is.InstanceOf<ExprListNode>());
        }

        [Test]
        public void NamedResultDefinitionTest()
        {
            this.AssertFunctionSignature(
                "func f() (x, y int) { return }",
                1,
                "f",
                "(int32 x, int32 y)"
            );

            this.AssertFunctionSignature(
                "func g() (ok bool, message string) { return }",
                1,
                "g",
                "(bool ok, string message)"
            );
        }

        [Test]
        public void FunctionReturnExpressionTest()
        {
            this.AssertReturnValue("func g() int { return 3; }", 3);
            this.AssertReturnValue("func g() int { return 3.3; }", 3.3);
            this.AssertReturnValue("func g() int { return 3 + 1 - 2*3; }", -2);
            this.AssertReturnValue("func g() int { return ((1 << 2) + 4) >> 3; }", ((1 << 2) + 4) >> 3);
            this.AssertReturnValue("func g() int { return 1.1 > 1.0 && 1.0 > 1.02; }", false);
            this.AssertReturnValue("func g() int { return 1.01 > 1.0 || 1.0 > 1.02; }", true);
        }


        protected override ASTNode GenerateAST(string src)
            => new GoASTBuilder().BuildFromSource(src, p => p.functionDecl());
    }
}
