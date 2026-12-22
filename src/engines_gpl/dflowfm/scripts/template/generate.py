#!/usr/bin/env python

"""
Parse a fortran file and generate BMI functions from templates.

Usage:
  generate-bmi [--fortranfiles-dir=<fortranfiles-dir>]... [--template-dir=<template-dir>] [--verbose]

BMI export metadata may contain "aliases": ["old_name", ...]. Each alias
inherits the variable's metadata and refers to the same internal variable.
"""

import os
import glob
import inspect
import re
import json
import logging
import fileinput

from docopt import docopt
from pathlib import Path
import mako.template
import mako.lookup


def main(fortranfiledirs, templatedir="templates"):
    """read the fortran files, parse them and apply them
    to the templates in templatedir"""

    variable_re = re.compile(
        r"""
    ^\s*                                                                 # start of the line
    ([!][$]BMIEXPORT\s*)?                                                # optionally allow commented variables, useful if they resolve to another (non-commented) variable via the JSON "internal:" attribute.
    (?P<fortrantype>(character|logical|double\s+precision|integer|real)) # type
    (\s*[(]\s*((?i:kind)\s*=\s*)?(?P<kind>\w+)\s*[)])?                   # optional kind, e.g. (kind=dp) or (dp)
    .*                                                                   # anything
    (::)                                                                 # double colon
    \s*                                                                  # possible spaces
    (?P<name>\w[\w\d]*)                                                  # the variable name
    (?P<dimension>([(][:,\w]+[)])?)                                      # dimension
    .*                                                                   # anything
    [!][<]?\s*                                                           # comment
    [[](?P<unit>[ \.\*\w/\d-]+)[]]                                       # unit
    \s*                                                                  # space
    (?P<description>.*?)                                                 # description
    \s*                                                                  # space
    ((?P<json>[{].*[}]))                                                 # JSON key-value pairs
    \s*                                                                  # space
    $                                                                    # end of line
    """,
        re.VERBOSE,
    )

    FORTRANTYPESMAP = {
        "logical": "bool",
        "character": "char",
        "double precision": "double",
        "real": "float",
        "integer": "int",
    }

    REALKINDSMAP = {
        "sp": "float",
        "hp": "double",
        "dp": "double",
        "fp": "double",
    }

    def bmi_type(fortrantype, kind, fortranfile, linenr):
        if fortrantype != "real" or kind is None:
            return FORTRANTYPESMAP[fortrantype]
        try:
            return REALKINDSMAP[kind.lower()]
        except KeyError:
            raise ValueError(f"Unsupported real kind '{kind}' in {fortranfile}:{linenr}") from None

    variables = []
    aliases = set()
    numv = 0
    for fdir in fortranfiledirs:
        for fortranfile in Path(fdir).read_text().splitlines():
            logging.info("Scanning file %s...", fortranfile)
            with open(Path(fortranfile)) as f:
                linenr = 0
                for line in f.readlines():
                    linenr = linenr + 1
                    match = variable_re.match(line)
                    if match:
                        # print '   ', line
                        variable = match.groupdict()
                        if variable["dimension"].strip():
                            variable["rank"] = variable["dimension"].count(",") + 1
                        else:
                            variable["rank"] = 0
                        variable["type"] = bmi_type(
                            variable["fortrantype"], variable.pop("kind"), fortranfile, linenr
                        )

                        try:
                            variable.update(json.loads(variable["json"]))
                        except ValueError as e:
                            logging.exception(
                                "Variable's JSON string could not be parsed: %s. File: %s, line %d.",
                                variable,
                                fortranfile,
                                linenr,
                            )

                        # shape overwrites rank
                        if "shape" in variable:
                            variable["rank"] = len(variable["shape"])

                        alias_names = variable.pop("aliases", [])
                        if not isinstance(alias_names, list) or any(
                            not isinstance(name, str) or not re.fullmatch(r"[\w/-]+", name, re.ASCII)
                            for name in alias_names
                        ):
                            raise ValueError(f"Invalid BMI aliases for {variable['name']} in {fortranfile}:{linenr}")

                        # print 'variable: ', variable
                        variables.append(variable)
                        for name in alias_names:
                            alias = variable.copy()
                            alias["name"] = name
                            alias["internal"] = variable.get("internal", variable["name"])
                            variables.append(alias)
                            aliases.add(name)
            logging.info("Extracted %d variables.", len(variables) - numv)
            numv = len(variables)

    for name in aliases:
        if sum(variable["name"] == name for variable in variables) > 1:
            raise ValueError(f"Duplicate BMI export name: {name}")

    logging.info("Total: extracted %d variables.", len(variables))

    # Create some extra variables that can be used in the template
    ISOTYPESMAP = {
        "bool": "logical(c_bool)",
        "char": "character(kind=c_char)",
        "double": "real(c_double)",
        "float": "real(c_float)",
        "int": "integer(c_int)",
    }

    def dimstr(shape):
        shapetxt = ",".join(shape)
        if shapetxt:
            return "(" + shapetxt + ")"
        else:
            return ""

    templates = [template for template in os.listdir(templatedir) if template.lower().endswith(".f90")]

    lookup = mako.lookup.TemplateLookup(directories=[templatedir], module_directory="/tmp/mako_modules")

    for template_name in templates:
        # template = lookup.get_template(template_name) # is not so nice on Windows: changes CRLF into CRCRLF.
        text = Path(templatedir, template_name).read_text()
        template = mako.template.Template(text=text)

        filename = template_name.replace(".f90", ".inc")
        with open(filename, "w") as f:
            # You can use all the local variables in the templates
            rendered = template.render(**locals())
            # print rendered
            f.write(rendered)


if __name__ == "__main__":
    arguments = docopt(__doc__)

    if arguments["--verbose"]:
        logging.basicConfig(level=logging.INFO)

    main(arguments["--fortranfiles-dir"] or "fortranfiledirs", arguments["--template-dir"] or "templates")
