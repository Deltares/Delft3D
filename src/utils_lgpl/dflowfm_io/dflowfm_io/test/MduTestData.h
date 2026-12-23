#pragma once

#include <dflowfm_io/IssueReport.h>
#include "MduConversion.h"
#include "MduData.h"
#include "MduSchema.h"

#include <ini/IniData.h>
#include <ini/IniFormatter.h>
#include <ini/IniSection.h>

#include <chrono>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace dflowfm_io::test
{

    inline const MduSchema& testSchema()
    {
        static const MduSchema schema = [] {
            // [general]
            SectionSchema general;
            general.name = "general";
            general.required = true;

            PropertySchema file_type;
            file_type.key = "fileType";
            file_type.value_type = ValueType::StringEnum;
            file_type.default_value = StringEnumValue{"modelDef"};
            file_type.description = "File type. Do not edit this.";
            file_type.required = true;
            file_type.enum_values = {{"modelDef"}};
            general.properties.push_back(file_type);

            PropertySchema file_version;
            file_version.key = "fileVersion";
            file_version.value_type = ValueType::String;
            file_version.default_value = std::string{"1.09"};
            file_version.description = "File version. Do not edit this.";
            file_version.required = true;
            general.properties.push_back(file_version);

            // [model]
            SectionSchema model;
            model.name = "model";
            model.status = {StatusType::Obsolete, "Section has been replaced with `[general]` section."};

            PropertySchema mdu_format_version;
            mdu_format_version.key = "mduFormatVersion";
            mdu_format_version.value_type = ValueType::String;
            mdu_format_version.description = "File version. Do not edit this.";
            mdu_format_version.status = {StatusType::Deprecated,
                                         "Keyword has been replaced with `[general] fileVersion`."};
            model.properties.push_back(mdu_format_version);

            PropertySchema program;
            program.key = "program";
            program.value_type = ValueType::String;
            program.default_value = std::string{"D-Flow FM"};
            program.description = "Program.";
            program.required = true;
            model.properties.push_back(program);

            PropertySchema auto_start;
            auto_start.key = "autoStart";
            auto_start.value_type = ValueType::IntEnum;
            auto_start.default_value = IntEnumValue{0};
            auto_start.description = "Autostart simulation after loading MDU or not.";
            auto_start.enum_values = {{"1"},
                                      {"2", {StatusType::Deprecated, "Option is deprecated."}},
                                      {"3", {StatusType::Obsolete, "Option is obsololete.", "2026.02"}}};
            model.properties.push_back(auto_start);

            PropertySchema convert_long_culverts;
            convert_long_culverts.key = "convertLongCulverts";
            convert_long_culverts.value_type = ValueType::IntBool;
            convert_long_culverts.default_value = false;
            convert_long_culverts.description = "Convert long culvert input to 1D2D long culverts.";
            convert_long_culverts.status = {StatusType::Obsolete, "Property is obsolete"};
            model.properties.push_back(convert_long_culverts);

            // [sediment]
            SectionSchema sediment;
            sediment.name = "sediment";
            sediment.status = {StatusType::Deprecated, "Section has been replaced with the `[morphology]` section."};

            PropertySchema mor_file;
            mor_file.key = "morFile";
            mor_file.value_type = ValueType::Path;
            mor_file.default_value = std::filesystem::path{"test.mor"};
            mor_file.description = "Morphology settings file.";
            mor_file.status = {StatusType::Deprecated, "Keyword has been moved to the `[morphology]` section."};
            sediment.properties.push_back(mor_file);

            PropertySchema mor_max_dt_eps;
            mor_max_dt_eps.key = "morMaxDtEps";
            mor_max_dt_eps.value_type = ValueType::Float;
            mor_max_dt_eps.default_value = 0.0;
            mor_max_dt_eps.description = "Maximum morphological time step tolerance.";
            mor_max_dt_eps.status = {StatusType::Obsolete, "Property is obsolete.", "2022.02"};
            sediment.properties.push_back(mor_max_dt_eps);

            PropertySchema nr_of_sed_fractions;
            nr_of_sed_fractions.key = "nrOfSedFractions";
            nr_of_sed_fractions.value_type = ValueType::Int;
            nr_of_sed_fractions.default_value = 0;
            nr_of_sed_fractions.description = "Number of sediment fractions.";
            sediment.properties.push_back(nr_of_sed_fractions);

            PropertySchema sediment_model_nr;
            sediment_model_nr.key = "sedimentModelNr";
            sediment_model_nr.value_type = ValueType::IntEnum;
            sediment_model_nr.default_value = IntEnumValue{0};
            sediment_model_nr.description = "Sediment model number.";
            sediment_model_nr.enum_values = {{"0"},
                                             {"1", {StatusType::Deprecated, "Option is deprecated."}},
                                             {"2", {StatusType::Obsolete, "Option is obsolete.", "2022.02"}}};
            sediment.properties.push_back(sediment_model_nr);

            // [geometry]
            SectionSchema geometry;
            geometry.name = "geometry";
            geometry.required = true;

            PropertySchema net_file;
            net_file.key = "netFile";
            net_file.value_type = ValueType::Path;
            net_file.default_value = std::filesystem::path{"test_net.nc"};
            net_file.description = "Net file (*_net.nc) containing mesh information.";
            net_file.required = true;
            geometry.properties.push_back(net_file);

            PropertySchema use_caching;
            use_caching.key = "useCaching";
            use_caching.value_type = ValueType::IntBool;
            use_caching.default_value = true;
            use_caching.description = "Use caching for geometrical/network-related items.";
            geometry.properties.push_back(use_caching);

            PropertySchema bed_lev_uni;
            bed_lev_uni.key = "bedLevUni";
            bed_lev_uni.value_type = ValueType::Float;
            bed_lev_uni.default_value = -5.0;
            bed_lev_uni.description = "Uniform bed level.";
            geometry.properties.push_back(bed_lev_uni);

            PropertySchema structure_file;
            structure_file.key = "structureFile";
            structure_file.value_type = ValueType::PathList;
            structure_file.default_value = std::vector<std::filesystem::path>{"structures.ini"};
            structure_file.description = "File (*.ini) containing list of hydraulic structures.";
            geometry.properties.push_back(structure_file);

            PropertySchema layer_type;
            layer_type.key = "layerType";
            layer_type.value_type = ValueType::IntEnum;
            layer_type.default_value = IntEnumValue{1};
            layer_type.description = "Vertical layer type.";
            layer_type.enum_values = {{"1"},
                                      {"2"},
                                      {"3", {StatusType::Deprecated, "Option is deprecated."}},
                                      {"4", {StatusType::Obsolete, "Option is obsololete.", "2026.02"}}};
            geometry.properties.push_back(layer_type);

            PropertySchema stretch_coef;
            stretch_coef.key = "stretchCoef";
            stretch_coef.value_type = ValueType::FloatList;
            stretch_coef.default_value = std::vector<double>{0.1, 0.3, 0.6};
            stretch_coef.description = "Coefficients for sigma layer.";
            geometry.properties.push_back(stretch_coef);

            PropertySchema active_processes;
            active_processes.key = "activeProcesses";
            active_processes.value_type = ValueType::StringList;
            active_processes.default_value = std::vector<std::string>{"Nitrification", "Denitrification", "Reaeration"};
            active_processes.description = "Active processes.";
            geometry.properties.push_back(active_processes);

            // [numerics]
            SectionSchema numerics;
            numerics.name = "numerics";

            PropertySchema max_non_linear_iterations;
            max_non_linear_iterations.key = "maxNonLinearIterations";
            max_non_linear_iterations.value_type = ValueType::Int;
            max_non_linear_iterations.default_value = 100;
            max_non_linear_iterations.description = "Maximal iterations in non-linear iteration loop.";
            numerics.properties.push_back(max_non_linear_iterations);

            PropertySchema time_step_type;
            time_step_type.key = "timeStepType";
            time_step_type.value_type = ValueType::IntEnum;
            time_step_type.default_value = IntEnumValue{0};
            time_step_type.description = "Type of time stepping.";
            time_step_type.enum_values = {{"0"}, {"1"}, {"2"}, {"3"}, {"4"}};
            numerics.properties.push_back(time_step_type);

            PropertySchema qh_relax;
            qh_relax.key = "qhRelax";
            qh_relax.value_type = ValueType::Float;
            qh_relax.default_value = 0.01;
            qh_relax.description = "Relaxation on Q-h open boundaries.";
            qh_relax.status = {StatusType::Obsolete, "Option no longer supported.", "2022.02"};
            numerics.properties.push_back(qh_relax);

            PropertySchema vertical_advection_type;
            vertical_advection_type.key = "verticalAdvectionType";
            vertical_advection_type.value_type = ValueType::StringEnum;
            vertical_advection_type.default_value = StringEnumValue{"higherOrderUpwindExplicit"};
            vertical_advection_type.description = "Vertical advection type for salinity.";
            vertical_advection_type.enum_values = {{"centralImplicit"}, {"higherOrderUpwindExplicit"}};
            numerics.properties.push_back(vertical_advection_type);

            PropertySchema vert_adv_typ_sal;
            vert_adv_typ_sal.key = "vertAdvTypSal";
            vert_adv_typ_sal.value_type = ValueType::IntEnum;
            vert_adv_typ_sal.default_value = IntEnumValue{6};
            vert_adv_typ_sal.description = "Vertical advection type for salinity.";
            vert_adv_typ_sal.status = {StatusType::Deprecated, "Use [numerics] verticalAdvectionType instead."};
            vert_adv_typ_sal.enum_values = {{"0", {StatusType::Obsolete, "Option is obsolete.", "2026.02"}},
                                            {"4", {StatusType::Deprecated, "Option is deprecated."}},
                                            {"6"}};
            numerics.properties.push_back(vert_adv_typ_sal);

            // [time]
            SectionSchema time;
            time.name = "time";

            PropertySchema ref_date;
            ref_date.key = "refDate";
            ref_date.value_type = ValueType::DateTime;
            ref_date.default_value = std::optional<std::chrono::system_clock::time_point>{
                std::chrono::sys_days{std::chrono::year{2000} / 1 / 1}};
            ref_date.format = FormatType::Date;
            ref_date.description = "Reference date.";
            time.properties.push_back(ref_date);

            PropertySchema t_start;
            t_start.key = "tStart";
            t_start.value_type = ValueType::DateTime;
            t_start.default_value = std::optional<std::chrono::system_clock::time_point>{
                std::chrono::sys_days{std::chrono::year{2000} / 1 / 1}};
            t_start.format = FormatType::DateTime;
            t_start.description = "Start time w.r.t. `refDate`.";
            time.properties.push_back(t_start);

            PropertySchema start_date_time;
            start_date_time.key = "startDateTime";
            start_date_time.value_type = ValueType::DateTime;
            start_date_time.default_value = std::optional<std::chrono::system_clock::time_point>{};
            start_date_time.format = FormatType::DateTime;
            start_date_time.description = "Computation start datetime.";
            time.properties.push_back(start_date_time);

            return MduSchema{"Test schema", {general, model, sediment, geometry, numerics, time}};
        }();

        return schema;
    }

    inline ini::IniData testIniData()
    {
        ini::IniData ini_data;
        const auto& mdu_schema = testSchema();
        for (const auto& section_schema : mdu_schema.sections())
        {
            if (section_schema.status.type == StatusType::Available)
            {
                ini::IniSection section(section_schema.name);
                for (const auto& prop_schema : section_schema.properties)
                    // Only add non-obsolete and non-deprecated properties so the ini data is valid.
                    if (prop_schema.status.type == StatusType::Available)
                        section.addProperty(prop_schema.key,
                                            conversion::valueToString(prop_schema, prop_schema.default_value));
                ini_data.addSection(std::move(section));
            }
        }
        return ini_data;
    }

    inline std::string testMduString() { return ini::format(testIniData()); }

    inline MduData testMduData() { return MduData(testSchema().defaultValues()); }

    inline PropertySchema makePropertySchema(ValueType type, std::optional<FormatType> format = std::nullopt,
                                             const std::string& key = "TestProperty")
    {
        PropertySchema schema;
        schema.key = key;
        schema.value_type = type;
        schema.format = format;
        return schema;
    }

    inline PropertySchema makeEnumSchema(ValueType type, std::vector<std::string> enum_values)
    {
        PropertySchema schema = makePropertySchema(type);
        for (const auto& value : enum_values) schema.enum_values.push_back({value});
        return schema;
    }

    inline SectionSchema makeSectionSchema(const std::string& name, std::vector<PropertySchema> properties = {})
    {
        SectionSchema section;
        section.name = name;
        section.properties = std::move(properties);
        return section;
    }

    inline const Issue* firstIssue(const IssueReport& report, Severity severity)
    {
        for (const auto& issue : report.getIssues())
            if (issue.severity == severity) return &issue;
        return nullptr;
    }

    inline bool hasIssue(const IssueReport& report, Severity severity)
    {
        return firstIssue(report, severity) != nullptr;
    }

    inline const Issue* findIssue(const IssueReport& report, Severity severity, const std::string& substring)
    {
        for (const auto& issue : report.getIssues())
            if (issue.severity == severity && issue.message.find(substring) != std::string::npos) return &issue;
        return nullptr;
    }

    inline const Issue* findIssue(const IssueReport& report, const std::string& substring)
    {
        for (const auto& issue : report.getIssues())
            if (issue.message.find(substring) != std::string::npos) return &issue;
        return nullptr;
    }

    inline std::pair<std::string, std::string> splitKey(const std::string& key)
    {
        const auto pos = key.find('.');
        if (pos == std::string::npos) throw std::runtime_error("Key has no '.' separator: " + key);
        return {key.substr(0, pos), key.substr(pos + 1)};
    }

} // namespace dflowfm_io::test
