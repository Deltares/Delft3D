#include "ini/IniParser.h"
#include "ini/IniData.h"
#include "ini/IniSection.h"
#include "ini/IniProperty.h"
#include "StringUtils.h"

#include <algorithm>
#include <format>
#include <sstream>
#include <stdexcept>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <vector>

namespace ini
{
    namespace
    {
        class ParsingContext
        {
        public:
            ParsingContext(IniScheme scheme, IniParserOptions options)
                : scheme_(std::move(scheme)), options_(std::move(options))
            {
            }

            IniData parse(std::istream& stream);

        private:
            IniScheme scheme_;
            IniParserOptions options_;

            IniData ini_data_;
            IniSection* current_section_{nullptr};
            IniProperty* current_property_{nullptr};

            std::vector<std::string> values_;
            std::vector<std::string> block_comments_;
            std::vector<std::string> inline_comments_;

            std::unordered_set<std::string> found_sections_;
            std::unordered_set<std::string> found_properties_;
            std::unordered_set<char> invalid_start_chars_;

            std::string current_line_;
            int line_number_{0};
            bool multi_line_continuation_{false};

            void setInvalidChars();
            void cleanCurrentLine();
            void stripByteOrderMark();
            void parseCurrentLine();

            bool isEmptyLine() const;
            bool isValidLineStart() const;
            bool isCommentLine() const;
            bool isSectionLine() const;
            bool isPropertyLine() const;
            bool isMultiLineContinuation() const;

            void handleInvalidLineFormat() const;

            void parseCommentLine();
            void parseSectionLine();
            void parsePropertyLine();
            void parseMultiLineValueLine();

            void validateSectionName(std::string_view name);
            void validatePropertyKey(std::string_view key);
            void validatePropertyValue(std::string_view value);

            void addNewSection(std::string name);
            void addNewProperty(std::string key, std::string value, std::string comment = {});
            void addValueAndComment(std::string value, std::string comment);
            void finalizeCurrentProperty();

            bool hasMultiLineContinuation(std::string_view value) const;
            std::string cleanupMultiLineValue(std::string value) const;
        };

        IniData ParsingContext::parse(std::istream& stream)
        {
            setInvalidChars();

            while (std::getline(stream, current_line_))
            {
                line_number_++;
                cleanCurrentLine();
                parseCurrentLine();
            }

            finalizeCurrentProperty();
            return std::move(ini_data_);
        }

        void ParsingContext::setInvalidChars()
        {
            invalid_start_chars_ = {'*', ':', ';', ']', '[', '\\', '?', '!', '@', '#', '$',
                                    '%', '^', '&', '(', ')', '<',  '>', '|', '~', '`'};

            invalid_start_chars_.erase(scheme_.comment_delimiter);
            invalid_start_chars_.erase(scheme_.section_start_delimiter);
        }

        void ParsingContext::cleanCurrentLine()
        {
            if (line_number_ == 1)
            {
                stripByteOrderMark();
            }

            current_line_.erase(std::remove(current_line_.begin(), current_line_.end(), '\0'), current_line_.end());
            std::replace(current_line_.begin(), current_line_.end(), '\t', ' ');
            current_line_ = trim(std::move(current_line_));
        }

        void ParsingContext::stripByteOrderMark()
        {
            constexpr std::string_view utf8_bom = "\xEF\xBB\xBF";
            if (current_line_.starts_with(utf8_bom))
            {
                current_line_.erase(0, utf8_bom.size());
            }
        }

        void ParsingContext::parseCurrentLine()
        {
            if (isEmptyLine())
            {
                return;
            }

            if (!isValidLineStart())
            {
                handleInvalidLineFormat();
            }

            if (isCommentLine())
            {
                parseCommentLine();
            }
            else if (isSectionLine())
            {
                finalizeCurrentProperty();
                parseSectionLine();
            }
            else if (isPropertyLine())
            {
                finalizeCurrentProperty();
                parsePropertyLine();
            }
            else if (isMultiLineContinuation())
            {
                parseMultiLineValueLine();
            }
            else
            {
                handleInvalidLineFormat();
            }
        }

        bool ParsingContext::isEmptyLine() const { return current_line_.empty(); }

        bool ParsingContext::isValidLineStart() const
        {
            return invalid_start_chars_.find(current_line_[0]) == invalid_start_chars_.end();
        }

        bool ParsingContext::isCommentLine() const { return current_line_[0] == scheme_.comment_delimiter; }

        bool ParsingContext::isSectionLine() const { return current_line_[0] == scheme_.section_start_delimiter; }

        bool ParsingContext::isPropertyLine() const
        {
            const std::size_t assignment_index = current_line_.find(scheme_.property_assignment_delimiter);
            const std::size_t comment_index = current_line_.find(scheme_.comment_delimiter);

            return assignment_index < comment_index;
        }

        bool ParsingContext::isMultiLineContinuation() const { return multi_line_continuation_; }

        void ParsingContext::handleInvalidLineFormat() const
        {
            throw std::runtime_error(std::format("Error on line {}: invalid INI-formatted text.", line_number_));
        }

        void ParsingContext::parseCommentLine()
        {
            if (!options_.parse_comments)
            {
                return;
            }

            const std::size_t comment_index = current_line_.find(scheme_.comment_delimiter);
            std::string comment = trim(current_line_.substr(comment_index + 1));

            block_comments_.push_back(std::move(comment));
        }

        void ParsingContext::parseSectionLine()
        {
            const std::size_t comment_index = current_line_.find(scheme_.comment_delimiter);
            const std::string section_part =
                comment_index != std::string::npos ? trim(current_line_.substr(0, comment_index)) : current_line_;

            const std::size_t end_index = section_part.rfind(scheme_.section_end_delimiter);

            if (end_index == std::string::npos || section_part.back() != scheme_.section_end_delimiter ||
                section_part.find(scheme_.section_start_delimiter, 1) != std::string::npos ||
                section_part.find(scheme_.section_end_delimiter) != end_index)
            {
                handleInvalidLineFormat();
            }

            std::string section_name = trim(section_part.substr(1, end_index - 1));

            validateSectionName(section_name);
            addNewSection(std::move(section_name));
        }

        void ParsingContext::validateSectionName(std::string_view name)
        {
            if (name.empty())
            {
                throw std::runtime_error(std::format("Error on line {}: section name cannot be empty.", line_number_));
            }

            if (!options_.allow_duplicate_sections && !found_sections_.insert(tolower(name)).second)
            {
                throw std::runtime_error(
                    std::format("Error on line {}: duplicate section with name '{}'.", line_number_, name));
            }

            if (!options_.allow_duplicate_properties)
            {
                found_properties_.clear();
            }
        }

        void ParsingContext::addNewSection(std::string name)
        {
            IniSection& section = ini_data_.addSection(std::move(name));

            section.setLineNumber(line_number_);
            section.addComments(std::move(block_comments_));

            current_section_ = &section;

            block_comments_.clear();
        }

        void ParsingContext::parsePropertyLine()
        {
            if (current_section_ == nullptr)
            {
                throw std::runtime_error(
                    std::format("Error on line {}: properties must be defined within a section.", line_number_));
            }

            const std::size_t assignment_index = current_line_.find(scheme_.property_assignment_delimiter);
            std::string key = trim(current_line_.substr(0, assignment_index));
            validatePropertyKey(key);

            const std::size_t value_start_index = assignment_index + 1;
            const std::size_t comment_index = current_line_.find(scheme_.comment_delimiter, value_start_index);

            std::string value = comment_index != std::string::npos
                                    ? trim(current_line_.substr(value_start_index, comment_index - value_start_index))
                                    : trim(current_line_.substr(value_start_index));
            validatePropertyValue(value);
            multi_line_continuation_ = hasMultiLineContinuation(value);
            value = cleanupMultiLineValue(std::move(value));

            std::string comment = (comment_index != std::string::npos && options_.parse_comments)
                                      ? trim(current_line_.substr(comment_index + 1))
                                      : std::string{};

            addNewProperty(std::move(key), std::move(value), std::move(comment));
        }

        void ParsingContext::validatePropertyKey(std::string_view key)
        {
            if (key.empty())
            {
                throw std::runtime_error(std::format("Error on line {}: property key cannot be empty.", line_number_));
            }

            if (!options_.allow_property_keys_with_spaces && key.find(' ') != std::string_view::npos)
            {
                throw std::runtime_error(
                    std::format("Error on line {}: property key cannot contain spaces.", line_number_));
            }

            if (!options_.allow_duplicate_properties && !found_properties_.insert(tolower(key)).second)
            {
                throw std::runtime_error(
                    std::format("Error on line {}: duplicate property with key '{}'.", line_number_, key));
            }
        }

        void ParsingContext::validatePropertyValue(std::string_view value)
        {
            if (!options_.allow_multi_line_values && scheme_.multi_line_value_delimiter.has_value() && !value.empty() &&
                value.back() == *scheme_.multi_line_value_delimiter)
            {
                throw std::runtime_error(
                    std::format("Error on line {}: multi-line values are not allowed.", line_number_));
            }
        }

        void ParsingContext::addNewProperty(std::string key, std::string value, std::string comment)
        {
            IniProperty& property = current_section_->addProperty(IniProperty{std::move(key)});
            property.setLineNumber(line_number_);
            current_property_ = &property;

            values_.push_back(std::move(value));
            inline_comments_.push_back(std::move(comment));
            block_comments_.clear();
        }

        void ParsingContext::parseMultiLineValueLine()
        {
            const std::size_t comment_index = current_line_.find(scheme_.comment_delimiter);

            std::string value =
                comment_index != std::string::npos ? trim(current_line_.substr(0, comment_index)) : trim(current_line_);
            multi_line_continuation_ = hasMultiLineContinuation(value);
            value = cleanupMultiLineValue(std::move(value));

            std::string comment = (comment_index != std::string::npos && options_.parse_comments)
                                      ? trim(current_line_.substr(comment_index + 1))
                                      : std::string{};

            addValueAndComment(std::move(value), std::move(comment));
        }

        void ParsingContext::addValueAndComment(std::string value, std::string comment)
        {
            values_.push_back(std::move(value));
            inline_comments_.push_back(std::move(comment));
            block_comments_.clear();
        }

        void ParsingContext::finalizeCurrentProperty()
        {
            multi_line_continuation_ = false;

            if (current_property_ == nullptr || values_.empty())
            {
                return;
            }

            std::ostringstream value_stream;
            for (std::size_t i = 0; i < values_.size(); ++i)
            {
                if (i > 0)
                {
                    value_stream << '\n';
                }
                value_stream << values_[i];
            }
            current_property_->setValue(trim(std::move(value_stream).str()));

            std::ostringstream comment_stream;
            for (std::size_t i = 0; i < inline_comments_.size(); ++i)
            {
                if (i > 0)
                {
                    comment_stream << '\n';
                }
                comment_stream << inline_comments_[i];
            }
            current_property_->setComment(trim(std::move(comment_stream).str()));

            values_.clear();
            inline_comments_.clear();
            current_property_ = nullptr;
        }

        bool ParsingContext::hasMultiLineContinuation(std::string_view value) const
        {
            return options_.allow_multi_line_values &&
                   (!scheme_.multi_line_value_delimiter.has_value() ||
                    (!value.empty() && value.back() == *scheme_.multi_line_value_delimiter));
        }

        std::string ParsingContext::cleanupMultiLineValue(std::string value) const
        {
            if (scheme_.multi_line_value_delimiter.has_value())
                value = trimEnd(std::move(value), *scheme_.multi_line_value_delimiter);
            value = trimEnd(std::move(value), ' ');
            return value;
        }

    } // namespace

    IniData parse(std::string_view ini, IniScheme scheme, IniParserOptions options)
    {
        std::istringstream stream{std::string(ini)};
        return parse(stream, std::move(scheme), std::move(options));
    }

    IniData parse(std::istream& stream, IniScheme scheme, IniParserOptions options)
    {
        return ParsingContext(std::move(scheme), std::move(options)).parse(stream);
    }

} // namespace ini
