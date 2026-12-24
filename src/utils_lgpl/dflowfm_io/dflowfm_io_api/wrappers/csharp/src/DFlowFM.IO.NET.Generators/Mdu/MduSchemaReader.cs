using System.Text.Json;

namespace DFlowFM.IO.NET.Generators.Mdu;

/// <summary>Reads the MDU JSON specification into the generator's schema model.</summary>
internal static class MduSchemaReader
{
    public static MduSchema Read(string json)
    {
        using JsonDocument document = JsonDocument.Parse(json);

        return new MduSchema(
            Sections: ReadArray(document.RootElement, "ini_sections", ReadSection));
    }

    private static MduSection ReadSection(JsonElement section)
    {
        return new MduSection(
            Name: GetRequiredString(section, "name"),
            Description: GetRequiredString(section, "description"),
            Status: ReadStatus(section),
            Properties: ReadArray(section, "ini_properties", ReadProperty));
    }

    private static MduProperty ReadProperty(JsonElement property)
    {
        JsonElement range = GetOptionalElement(GetOptionalElement(property, "validation"), "range");

        return new MduProperty(
            Key: GetRequiredString(property, "key"),
            Description: GetRequiredString(property, "description"),
            ValueType: ReadValueType(property),
            Unit: GetOptionalString(property, "unit"),
            Status: ReadStatus(property),
            DefaultValue: GetOptionalValue(property, "default_value"),
            Min: ReadBound(range, "min_inclusive", "min_exclusive"),
            Max: ReadBound(range, "max_inclusive", "max_exclusive"),
            EnumValues: ReadObject(property, "enum_values", ReadEnumValue));
    }

    private static MduEnumValue ReadEnumValue(string value, JsonElement enumValue)
    {
        bool isDescriptionOnly = enumValue.ValueKind == JsonValueKind.String;

        return new MduEnumValue(
            Value: value,
            Description: isDescriptionOnly ? enumValue.GetString()! : GetRequiredString(enumValue, "description"),
            Status: isDescriptionOnly ? MduStatus.Available : ReadStatus(enumValue));
    }

    private static MduBound? ReadBound(JsonElement range, string inclusiveName, string exclusiveName)
    {
        if (GetOptionalValue(range, inclusiveName) is { } inclusiveValue)
        {
            return new MduBound(Value: inclusiveValue, IsInclusive: true);
        }

        if (GetOptionalValue(range, exclusiveName) is { } exclusiveValue)
        {
            return new MduBound(Value: exclusiveValue, IsInclusive: false);
        }

        return null;
    }

    private static MduValueType ReadValueType(JsonElement property)
    {
        string value = GetRequiredString(property, "value_type");

        return value switch
        {
            "int" => MduValueType.Int,
            "intbool" => MduValueType.Bool,
            "float" => MduValueType.Double,
            "string" => MduValueType.String,
            "path" => MduValueType.Path,
            "datetime" => MduValueType.DateTime,
            "enum" => MduValueType.StringEnum,
            "intenum" => MduValueType.IntEnum,
            "list[float]" => MduValueType.DoubleList,
            "list[string]" => MduValueType.StringList,
            "list[path]" => MduValueType.PathList,
            _ => throw new JsonException($"Unknown MDU schema value type '{value}'.")
        };
    }

    private static MduStatus ReadStatus(JsonElement element)
    {
        JsonElement status = GetOptionalElement(element, "status");
        if (status.ValueKind == JsonValueKind.Undefined)
        {
            return MduStatus.Available;
        }

        string value = GetRequiredString(status, "value");

        return value switch
        {
            "GA" => MduStatus.Available,
            "research" => MduStatus.Research,
            "deprecated" => MduStatus.Deprecated,
            "obsolete" => MduStatus.Obsolete,
            _ => throw new JsonException($"Unknown MDU schema status '{value}'.")
        };
    }

    private static IReadOnlyList<T> ReadArray<T>(JsonElement element, string name, Func<JsonElement, T> read)
    {
        JsonElement array = GetOptionalElement(element, name);
        if (array.ValueKind == JsonValueKind.Undefined)
        {
            return (T[])[];
        }

        return [.. array.EnumerateArray().Select(read)];
    }

    private static IReadOnlyList<T> ReadObject<T>(JsonElement element, string name, Func<string, JsonElement, T> read)
    {
        JsonElement obj = GetOptionalElement(element, name);
        if (obj.ValueKind == JsonValueKind.Undefined)
        {
            return [];
        }

        return [.. obj.EnumerateObject().Select(member => read(member.Name, member.Value))];
    }

    private static string GetRequiredString(JsonElement element, string name)
    {
        return GetOptionalString(element, name)
               ?? throw new JsonException($"Missing required MDU schema member '{name}'.");
    }

    private static string? GetOptionalString(JsonElement element, string name)
    {
        JsonElement value = GetOptionalElement(element, name);

        return value.ValueKind == JsonValueKind.Undefined ? null : value.GetString();
    }

    private static string? GetOptionalValue(JsonElement element, string name)
    {
        return ToValueString(GetOptionalElement(element, name));
    }

    private static JsonElement GetOptionalElement(JsonElement element, string name)
    {
        return element.ValueKind == JsonValueKind.Object && element.TryGetProperty(name, out JsonElement value)
            ? value
            : default;
    }

    private static string? ToValueString(JsonElement value)
    {
        return value.ValueKind switch
        {
            JsonValueKind.Undefined or JsonValueKind.Null => null,
            JsonValueKind.String => value.GetString(),
            JsonValueKind.Array => string.Join(" ", value.EnumerateArray().Select(ToValueString)),
            _ => value.GetRawText()
        };
    }
}
