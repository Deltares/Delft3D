#include "ini/IniFile.h"
#include "ini/IniFormatter.h"
#include "ini/IniParser.h"

#include <fstream>
#include <stdexcept>

namespace ini
{
    IniData load(const std::filesystem::path& path, const IniFileOptions& options)
    {
        if (path.empty())
        {
            throw std::invalid_argument("Path must not be empty.");
        }

        std::ifstream in(path);
        if (!in.is_open())
        {
            throw std::ios_base::failure("Failed to open file for reading: " + path.string());
        }

        return load(in, options);
    }

    IniData load(std::istream& in, const IniFileOptions& options)
    {
        if (in.fail())
        {
            throw std::ios_base::failure("Stream is not in a readable state.");
        }

        IniData parsed = parse(in, options.scheme, options.parser_options);
        if (in.bad() || (in.fail() && !in.eof()))
        {
            throw std::ios_base::failure("Failed to read INI stream.");
        }
        return parsed;
    }

    void save(const std::filesystem::path& path, const IniData& data, const IniFileOptions& options)
    {
        if (path.empty())
        {
            throw std::invalid_argument("Path must not be empty.");
        }

        std::ofstream out(path);
        if (!out.is_open())
        {
            throw std::ios_base::failure("Failed to open file for writing: " + path.string());
        }

        save(out, data, options);
        out.close();
        if (out.fail())
        {
            throw std::ios_base::failure("Failed to close file after writing: " + path.string());
        }
    }

    void save(std::ostream& out, const IniData& data, const IniFileOptions& options)
    {
        if (out.fail())
        {
            throw std::ios_base::failure("Stream is not in a writable state.");
        }

        format(data, out, options.scheme, options.formatter_options);
        if (out.fail())
        {
            throw std::ios_base::failure("Failed to write INI stream.");
        }
    }

} // namespace ini
