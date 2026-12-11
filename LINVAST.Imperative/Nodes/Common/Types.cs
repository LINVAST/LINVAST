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


using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace LINVAST.Imperative.Nodes.Common
{
    /// <summary>
    /// Provides mappings between language type names and .NET <see cref="TypeCode"/> values.
    /// </summary>
    public static class Types
    {
        private static readonly ImmutableDictionary<string, (TypeCode Code, int Size)> _types =
            new Dictionary<string, (TypeCode, int)>()
            {
                { "bool", (TypeCode.Boolean, 1) },
                { "boolean", (TypeCode.Boolean, 1) },
                { "byte", (TypeCode.Byte, 1) },
                { "signed byte", (TypeCode.SByte, 1) },
                { "int8", (TypeCode.SByte, 1) },
                { "uint8", (TypeCode.Byte, 1) },
                { "char", (TypeCode.Char, 2) },
                { "int16", (TypeCode.Int16, 2) },
                { "short", (TypeCode.Int16, 2) },
                { "signed short", (TypeCode.Int16, 2) },
                { "uint16", (TypeCode.UInt16, 2) },
                { "unsigned short", (TypeCode.UInt16, 2) },
                { "int32", (TypeCode.Int32, 4) },
                { "int", (TypeCode.Int32, 4) },
                { "signed int", (TypeCode.Int32, 4) },
                { "uint32", (TypeCode.UInt32, 4) },
                { "unsigned int", (TypeCode.UInt32, 4) },
                { "int64", (TypeCode.Int64, 8) },
                { "long", (TypeCode.Int64, 8) },
                { "long long", (TypeCode.Int64, 8) },
                { "signed long", (TypeCode.Int64, 8) },
                { "signed long long", (TypeCode.Int64, 8) },
                { "uint64", (TypeCode.UInt64, 8) },
                { "unsigned long", (TypeCode.UInt64, 8) },
                { "unsigned long long", (TypeCode.UInt64, 8) },
                { "float32", (TypeCode.Single, 4) },
                { "float", (TypeCode.Single, 4) },
                { "single", (TypeCode.Single, 4) },
                { "float64", (TypeCode.Double, 8) },
                { "double", (TypeCode.Double, 8) },
                { "real", (TypeCode.Double, 8) },
                { "decimal", (TypeCode.Decimal, 16) },
                { "string", (TypeCode.String, 0) },
                { "object", (TypeCode.Object, 0) },
                { "void", (TypeCode.Empty, 0) },
            }.ToImmutableDictionary();


        /// <summary>
        /// Gets the <see cref="TypeCode"/> for the specified type name.
        /// </summary>
        /// <param name="name">The type name to look up.</param>
        /// <returns>The corresponding <see cref="TypeCode"/>, or <c>null</c> if the type name is unknown.</returns>
        public static TypeCode? TypeCodeFor(string name)
            => _types.GetValueOrDefault(name.ToLower()).Code;

        /// <summary>
        /// Gets the size in bytes for the specified type name.
        /// </summary>
        /// <param name="name">The type name to look up.</param>
        /// <returns>The size in bytes, or <c>null</c> if the type name is unknown or has no fixed size (e.g., string, object).</returns>
        public static int? SizeFor(string name)
        {
            var entry = _types.GetValueOrDefault(name.ToLower());
            return entry.Code != TypeCode.Empty ? entry.Size : (int?)null;
        }

        /// <summary>
        /// Converts a <see cref="TypeCode"/> to its corresponding .NET <see cref="Type"/>.
        /// </summary>
        /// <param name="code">The type code to convert.</param>
        /// <returns>The corresponding <see cref="Type"/>, or <c>null</c> if the type code is not mapped.</returns>
        public static Type? ToType(this TypeCode code)
        {
            return code switch
            {
                TypeCode.Boolean => typeof(bool),
                TypeCode.Byte => typeof(byte),
                TypeCode.Char => typeof(char),
                TypeCode.DateTime => typeof(DateTime),
                TypeCode.DBNull => typeof(DBNull),
                TypeCode.Decimal => typeof(decimal),
                TypeCode.Double => typeof(double),
                TypeCode.Empty => null,
                TypeCode.Int16 => typeof(short),
                TypeCode.Int32 => typeof(int),
                TypeCode.Int64 => typeof(long),
                TypeCode.Object => typeof(object),
                TypeCode.SByte => typeof(sbyte),
                TypeCode.Single => typeof(float),
                TypeCode.String => typeof(string),
                TypeCode.UInt16 => typeof(ushort),
                TypeCode.UInt32 => typeof(uint),
                TypeCode.UInt64 => typeof(ulong),
                _ => null,
            };
        }
    }
}
