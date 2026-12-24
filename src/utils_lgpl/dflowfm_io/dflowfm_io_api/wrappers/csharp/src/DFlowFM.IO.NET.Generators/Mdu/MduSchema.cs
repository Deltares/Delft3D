namespace DFlowFM.IO.NET.Generators.Mdu;

internal sealed record MduSchema(
    IReadOnlyList<MduSection> Sections);

internal sealed record MduSection(
    string Name,
    string Description,
    MduStatus Status,
    IReadOnlyList<MduProperty> Properties);

internal sealed record MduProperty(
    string Key,
    string Description,
    MduValueType ValueType,
    string? Unit,
    MduStatus Status,
    string? DefaultValue,
    MduBound? Min,
    MduBound? Max,
    IReadOnlyList<MduEnumValue> EnumValues);

internal sealed record MduBound(
    string Value,
    bool IsInclusive);

internal sealed record MduEnumValue(
    string Value,
    string Description,
    MduStatus Status);

internal enum MduValueType
{
    Int,
    Bool,
    Double,
    String,
    Path,
    DateTime,
    StringEnum,
    IntEnum,
    DoubleList,
    StringList,
    PathList
}

internal enum MduStatus
{
    Available,
    Research,
    Deprecated,
    Obsolete
}