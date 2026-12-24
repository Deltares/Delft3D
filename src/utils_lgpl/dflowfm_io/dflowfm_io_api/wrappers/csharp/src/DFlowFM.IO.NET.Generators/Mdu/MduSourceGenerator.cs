using System.Globalization;
using System.Text;

using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.Text;

namespace DFlowFM.IO.NET.Generators.Mdu;

[Generator]
internal sealed class MduSourceGenerator : IIncrementalGenerator
{
    public void Initialize(IncrementalGeneratorInitializationContext context)
    {
        IncrementalValuesProvider<AdditionalText> mduJson =
            context.AdditionalTextsProvider.Where(static f => Path.GetFileName(f.Path) == "mdu.json");

        context.RegisterSourceOutput(mduJson, static (ctx, file) =>
        {
            string json = file.GetText(ctx.CancellationToken)?.ToString()!;
            MduSchema schema = MduSchemaReader.Read(json);

            WriteSchema(ctx, schema);
        });
    }

    private static void WriteSchema(SourceProductionContext ctx, MduSchema schema)
    {
        StringBuilder sb = new();

        AppendHeader(sb);

        // Usings
        sb.AppendLine("using System.Collections.Generic;");
        sb.AppendLine("using System.Linq;");
        sb.AppendLine();
        sb.AppendLine("namespace DFlowFM.IO.Mdu;");
        sb.AppendLine();

        // Class
        sb.AppendLine("/// <summary>The complete generated schema for an MDU file.</summary>");
        sb.AppendLine("public static partial class MduSchema");
        sb.AppendLine("{");

        // Schema definition
        sb.AppendLine("    private static readonly MduSectionSchema[] _sections =");
        sb.AppendLine("    {");

        foreach (MduSection section in schema.Sections.Where(IsIncluded))
        {
            WriteSectionSchema(sb, section);
        }

        sb.AppendLine("    };");
        sb.AppendLine("}");

        ctx.AddSource("MduSchema.g.cs", SourceText.From(sb.ToString(), Encoding.UTF8));
    }

    private static void WriteSectionSchema(StringBuilder sb, MduSection section)
    {
        sb.AppendLine("        new MduSectionSchema");
        sb.AppendLine("        {");
        sb.AppendLine($"            Name = \"{section.Name}\",");
        sb.AppendLine($"            Description = \"{EscapeString(section.Description)}\",");
        sb.AppendLine("            Properties = new MduPropertySchema[]");
        sb.AppendLine("            {");

        foreach (MduProperty property in section.Properties.Where(IsIncluded))
        {
            WritePropertySchema(sb, section, property);
        }

        sb.AppendLine("            },");
        sb.AppendLine("        },");
    }

    private static void WritePropertySchema(StringBuilder sb, MduSection section, MduProperty property)
    {
        string fullyQualifiedKey = ToFullyQualifiedKey(section.Name, property.Key);

        sb.AppendLine("                new MduPropertySchema");
        sb.AppendLine("                {");
        sb.AppendLine($"                    Key = \"{property.Key}\",");
        sb.AppendLine($"                    Section = \"{section.Name}\",");
        sb.AppendLine($"                    FullyQualifiedKey = \"{fullyQualifiedKey}\",");
        sb.AppendLine($"                    Description = \"{EscapeString(property.Description)}\",");
        sb.AppendLine($"                    ValueType = MduValueType.{property.ValueType},");

        if (!string.IsNullOrEmpty(property.Unit))
        {
            sb.AppendLine($"                    Unit = \"{EscapeString(property.Unit!)}\",");
        }

        if (!string.IsNullOrEmpty(property.DefaultValue))
        {
            sb.AppendLine($"                    DefaultValue = \"{EscapeString(property.DefaultValue!)}\",");
        }

        if (property.Min is { } min)
        {
            sb.AppendLine($"                    MinValue = \"{min.Value}\",");
        }

        if (property.Max is { } max)
        {
            sb.AppendLine($"                    MaxValue = \"{max.Value}\",");
        }

        MduEnumValue[] enumValues = [.. property.EnumValues.Where(IsIncluded)];
        if (enumValues.Length > 0)
        {
            sb.AppendLine("                    EnumValues =");
            sb.AppendLine("                    [");

            bool isIntEnum = property.ValueType == MduValueType.IntEnum;
            for (int index = 0; index < enumValues.Length; index++)
            {
                MduEnumValue enumValue = enumValues[index];
                string intValue = isIntEnum ? enumValue.Value : index.ToString(CultureInfo.InvariantCulture);
                string stringValue = isIntEnum ? enumValue.Value : EscapeString(enumValue.Value);

                sb.AppendLine("                        new MduEnumValue");
                sb.AppendLine("                        {");
                sb.AppendLine($"                            IntValue = {intValue},");
                sb.AppendLine($"                            StringValue = \"{stringValue}\",");
                sb.AppendLine($"                            Description = \"{EscapeString(enumValue.Description)}\",");
                sb.AppendLine("                        },");
            }

            sb.AppendLine("                    ],");
        }

        sb.AppendLine("                },");
    }

    private static void AppendHeader(StringBuilder sb)
    {
        sb.AppendLine("// <auto-generated>");
        sb.AppendLine("//   This file was generated from mdu.json. Do not edit manually.");
        sb.AppendLine("// </auto-generated>");
        sb.AppendLine();
    }

    private static string ToFullyQualifiedKey(string name, string key)
    {
        return $"{name.ToLowerInvariant()}.{key.ToLowerInvariant()}";
    }

    private static bool IsIncluded(MduSection section)
    {
        return IsIncluded(section.Status) && section.Properties.Any(IsIncluded);
    }

    private static bool IsIncluded(MduProperty property)
    {
        return IsIncluded(property.Status);
    }

    private static bool IsIncluded(MduEnumValue enumValue)
    {
        return IsIncluded(enumValue.Status);
    }

    private static bool IsIncluded(MduStatus status)
    {
        return status is not MduStatus.Obsolete;
    }

    private static string EscapeString(string text)
    {
        return text.Replace("\\", @"\\")
            .Replace("\"", "\\\"")
            .Replace("\r", "\\r")
            .Replace("\n", "\\n")
            .Replace("\t", "\\t");
    }
}