# Unnecessary stream moves

| Location | Line | Mistake | Suggested fix |
|---|---:|---|---|
| dflowfm_ini_parser/src/IniValueConversion.cpp | 51 | `std::move(oss).str()` unnecessarily moves the stream | `return oss.str();` |
| dflowfm_ini_parser/src/IniFormatter.cpp | 163 | `std::move(oss).str()` unnecessarily moves the stream | `return oss.str();` |
| dflowfm_io/src/IssueReport.cpp | 56 | `std::move(oss).str()` unnecessarily moves the stream | `return oss.str();` |
| dflowfm_ini_parser/include/ini/IniValueConversion.h | 86 | `std::move(oss).str()` unnecessarily moves the stream | `return oss.str();` |

# std::string argument and std::string_view review

| Location | Line | Review comment |
|---|---:|---|
| dflowfm_ini_parser/include/ini/IniData.h | 34 | `AddSection(std::string name)` is a sink and storing it in the data structure: by-value plus `std::move(name)` is appropriate. |
| dflowfm_ini_parser/include/ini/IniData.h; dflowfm_ini_parser/src/IniData.cpp | 107; 120 | `RemoveAllSections(std::string name)` only reads and compares `name`. Use `std::string_view name` and capture it safely in the predicate. |
| dflowfm_ini_parser/include/ini/IniData.h; dflowfm_ini_parser/src/IniData.cpp | 122; 137 | `RenameSections(std::string oldName, std::string newName)` only reads both strings. Use `std::string_view` for both parameters. |
| dflowfm_ini_parser/include/ini/IniSection.h; dflowfm_ini_parser/src/IniSection.cpp | 148; 83 | `GetPropertyValue(..., const std::string& defaultValue)` is read-only. Use `std::string_view defaultValue`, and return `std::string(defaultValue)` on the fallback paths. |
| dflowfm_ini_parser/include/ini/IniSection.h; dflowfm_ini_parser/src/IniSection.cpp | 226; 113 | `SetPropertyValue(std::string_view key, std::string value)` is a sink for `value`, so by-value plus `std::move(value)` is appropriate; `key` is already `std::string_view`. |
| dflowfm_ini_parser/include/ini/IniSection.h; dflowfm_ini_parser/src/IniSection.cpp | 278; 135 | `RemoveAllProperties(std::string key)` only reads and compares `key`. Use `std::string_view key`. |
| dflowfm_ini_parser/include/ini/IniSection.h; dflowfm_ini_parser/src/IniSection.cpp | 293; 152 | `RenameProperties(std::string oldKey, std::string newKey)` only reads both strings. Use `std::string_view` for both parameters. |
| dflowfm_ini_parser/include/ini/IniSection.h | 297 | `AddComment(std::string comment)` is a sink and should remain by value, preferably followed by `std::move(comment)`. |
| dflowfm_ini_parser/include/ini/IniProperty.h; dflowfm_ini_parser/src/IniProperty.cpp | 25; 10 | `IniProperty(std::string key, std::string value, std::string comment)` is a sink for all three strings. By-value construction plus moves is appropriate. |
| dflowfm_ini_parser/include/ini/IniProperty.h | 44, 51 | `SetValue(std::string value)` and `SetComment(std::string value)` are sinks. By-value plus `std::move(value)` is appropriate. |
| dflowfm_ini_parser/include/ini/IniProperty.h | 64 | `IniProperty::Create(std::string key, std::string value)` is a sink for both strings. By-value plus moves is appropriate. |
| dflowfm_ini_parser/include/ini/IniSection.h | 67, 76, 94, 105 | Template overloads use `std::string key` because the key is stored or moved through an `IniProperty::Create` call. Keep by-value; where the key is not stored, use `std::string_view`. |
| dflowfm_ini_parser/include/ini/IniProperty.h | 66, 78, 89 | `Create` overloads use `std::string key` as a sink and move it into `IniProperty`. That is appropriate. |
| dflowfm_ini_parser/src/private_headers/StringUtils.h | 35 | `trim(std::string s)` copies lvalues and moves rvalues, so by-value is useful for rvalue-heavy parser paths. An alternative `std::string_view` overload would avoid ownership transfer but may add allocation/copy in both cases. |
| dflowfm_ini_parser/src/IniValueConversion.cpp | 82 | `ParseNumber(const std::string& value)` only reads `value`. Accept `std::string_view value` instead. |
| dflowfm_ini_parser/include/ini/IniValueConversion.h | 66 | `ToString(const std::string& value)` only reads and returns no view because the result is owned. `std::string_view` is preferable and avoids tying the parameter to a `std::string` object. |
| dflowfm_io/include/dflowfm_io/IssueReport.h; dflowfm_io/src/IssueReport.cpp | 76; 8 | `AddIssue(..., std::string message)` is a sink. By-value plus `std::move(message)` is appropriate. |
| dflowfm_io/src/private_headers/MduSchema.h; dflowfm_io/src/MduSchema.cpp | 93; 12 | `MduSchema(std::string description, std::vector<SectionSchema> sections)` is a sink for both arguments. By-value plus moves is appropriate. |
