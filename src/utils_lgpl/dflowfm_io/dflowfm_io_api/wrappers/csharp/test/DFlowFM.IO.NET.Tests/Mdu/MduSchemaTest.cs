using System.Globalization;

using DFlowFM.IO.Mdu;

using NUnit.Framework;

namespace DFlowFM.IO.Tests.Mdu;

[TestFixture]
public sealed class MduSchemaTest
{
    [Test]
    public void Sections_IsNotEmpty()
    {
        Assert.That(MduSchema.Sections, Is.Not.Empty);
    }

    [Test]
    public void AllProperties_IsNotEmpty()
    {
        Assert.That(MduSchema.AllProperties, Is.Not.Empty);
    }

    [Test]
    public void PropertiesByKey_IsNotEmpty()
    {
        Assert.That(MduSchema.PropertiesByKey, Is.Not.Empty);
    }

    [Test]
    public void AllProperties_EqualsFlattenedSectionProperties()
    {
        IEnumerable<MduPropertySchema> expected =
            MduSchema.Sections.SelectMany(section => section.Properties);

        Assert.That(MduSchema.AllProperties, Is.EqualTo(expected));
    }

    [Test]
    public void PropertiesByKey_ContainsEveryProperty()
    {
        IEnumerable<string> expectedKeys =
            MduSchema.AllProperties.Select(property => property.FullyQualifiedKey);

        Assert.That(MduSchema.PropertiesByKey.Keys, Is.EqualTo(expectedKeys));
    }

    [Test]
    public void PropertiesByKey_IsKeyedByFullyQualifiedKey()
    {
        IEnumerable<string> expectedKeys =
            MduSchema.PropertiesByKey.Select(entry => entry.Value.FullyQualifiedKey);

        Assert.That(MduSchema.PropertiesByKey.Select(entry => entry.Key), Is.EqualTo(expectedKeys));
    }

    [Test]
    public void FullyQualifiedKeys_AreUnique()
    {
        IEnumerable<string> keys =
            MduSchema.AllProperties.Select(property => property.FullyQualifiedKey);

        Assert.That(keys, Is.Unique);
    }

    [Test]
    public void FullyQualifiedKey_CombinesSectionAndKey()
    {
        IEnumerable<string> expectedKeys =
            MduSchema.AllProperties.Select(property => $"{property.Section}.{property.Key}");

        Assert.That(
            MduSchema.AllProperties.Select(property => property.FullyQualifiedKey),
            Is.EqualTo(expectedKeys).IgnoreCase);
    }

    [Test]
    public void EverySection_HasProperties()
    {
        using (Assert.EnterMultipleScope())
        {
            Assert.That(MduSchema.Sections.Select(section => section.Name), Has.All.Not.Empty);
            Assert.That(MduSchema.Sections.Select(section => section.Properties), Has.All.Not.Empty);
        }
    }

    [Test]
    public void SectionNames_AreUnique()
    {
        IEnumerable<string> names =
            MduSchema.Sections.Select(section => section.Name);

        Assert.That(names, Is.Unique);
    }

    [Test]
    public void EveryProperty_HasRequiredMetadata()
    {
        using (Assert.EnterMultipleScope())
        {
            Assert.That(MduSchema.AllProperties.Select(property => property.Key), Has.All.Not.Empty);
            Assert.That(MduSchema.AllProperties.Select(property => property.FullyQualifiedKey), Has.All.Not.Empty);
            Assert.That(MduSchema.AllProperties.Select(property => property.Section), Has.All.Not.Empty);
        }
    }

    [Test]
    public void EveryEnumProperty_HasEnumValues()
    {
        Assert.That(
            MduSchema.AllProperties
                .Where(p => p.ValueType is MduValueType.StringEnum or MduValueType.IntEnum)
                .Select(p => p.EnumValues),
            Has.All.Not.Empty);
    }

    [Test]
    public void EveryNonEnumProperty_HasNoEnumValues()
    {
        Assert.That(
            MduSchema.AllProperties
                .Where(p => p.ValueType is not MduValueType.StringEnum and not MduValueType.IntEnum)
                .Select(p => p.EnumValues),
            Has.All.Empty);
    }

    [Test]
    public void EveryIntEnumProperty_HasIntValuesMatchingStringValues()
    {
        IReadOnlyList<MduEnumValue> enumValues =
        [
            .. MduSchema.AllProperties
                .Where(p => p.ValueType is MduValueType.IntEnum)
                .SelectMany(p => p.EnumValues)
        ];

        Assert.That(
            enumValues.Select(v => v.IntValue.ToString(CultureInfo.InvariantCulture)),
            Is.EqualTo(enumValues.Select(v => v.StringValue)));
    }

    [Test]
    public void EveryStringEnumProperty_HasSequentialIntValues()
    {
        IReadOnlyList<IReadOnlyList<MduEnumValue>> enumValueLists =
        [
            .. MduSchema.AllProperties
                .Where(p => p.ValueType is MduValueType.StringEnum)
                .Select(p => p.EnumValues)
        ];

        Assert.That(
            enumValueLists.Select(values => values.Select(v => v.IntValue)),
            Is.EqualTo(enumValueLists.Select(values => Enumerable.Range(0, values.Count))));
    }

    [Test]
    public void EveryPropertySection_MatchesItsOwningSection()
    {
        IEnumerable<string> expectedSections =
            MduSchema.Sections.SelectMany(section => section.Properties.Select(_ => section.Name));
        IEnumerable<string> actualSections =
            MduSchema.Sections.SelectMany(section => section.Properties.Select(property => property.Section));

        Assert.That(actualSections, Is.EqualTo(expectedSections));
    }

    [Test]
    public void TryGetProperty_WithKnownKey_ReturnsTrueAndSchema()
    {
        MduPropertySchema propertySchema = MduSchema.AllProperties[0];

        bool found = MduSchema.TryGetProperty(propertySchema.FullyQualifiedKey, out MduPropertySchema? actual);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(found, Is.True);
            Assert.That(actual, Is.SameAs(propertySchema));
        }
    }

    [Test]
    public void TryGetProperty_IsCaseInsensitive()
    {
        MduPropertySchema propertySchema = MduSchema.AllProperties[0];
        string uppercaseKey = propertySchema.FullyQualifiedKey.ToUpperInvariant();

        bool found = MduSchema.TryGetProperty(uppercaseKey, out MduPropertySchema? actual);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(found, Is.True);
            Assert.That(actual, Is.SameAs(propertySchema));
        }
    }

    [Test]
    public void TryGetProperty_WithUnknownKey_ReturnsFalseAndNull()
    {
        bool found = MduSchema.TryGetProperty("does.notexist", out MduPropertySchema? schema);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(found, Is.False);
            Assert.That(schema, Is.Null);
        }
    }

    [TestCase(null)]
    [TestCase("")]
    [TestCase("   ")]
    public void TryGetProperty_WithNullEmptyOrWhitespaceKey_ReturnsFalse(string? key)
    {
        bool found = MduSchema.TryGetProperty(key, out MduPropertySchema? schema);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(found, Is.False);
            Assert.That(schema, Is.Null);
        }
    }
}