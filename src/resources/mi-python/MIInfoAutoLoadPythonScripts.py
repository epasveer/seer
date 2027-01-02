# SPDX-FileCopyrightText: 2027 Ernie Pasveer <epasveer@att.net>
#
# SPDX-License-Identifier: MIT

import re

#
# Python MI command to manage gdb's "info auto-load python-scripts" command..
#
#   https://sourceware.org/gdb/current/onlinedocs/gdb.html/dotdebug_005fgdb_005fscripts-section.html
#   https://sourceware.org/gdb/current/onlinedocs/gdb.html/Python-Auto_002dloading.html
#

class MIInfoAutoLoadPythonScripts(gdb.MICommand):
    """
    Run the 'info auto-load python-scripts' command.

    -info-auto-load-python-scripts SCRIPT

        SCRIPT is the name of the python script. It is matched exactly, not as a regexp.

    Returns the script and if gdb has auto-loaded it. 'fullname' is only there if gdb knows it.

        ^done,auto-load-scripts=[{name="...",loaded="Yes",fullname="..."}]
        ^done,auto-load-scripts=[{name="...",loaded="No"}]

    Returns an empty list if the program doesn't ask for the script.

        ^done,auto-load-scripts=[]
    """

    def __init__(self, name):
        super(MIInfoAutoLoadPythonScripts, self).__init__(name)

    def invoke(self, argv):
        if len(argv) != 1:
            raise gdb.GdbError("-info-auto-load-python-scripts: Usage: SCRIPT")

        scriptentries = []

        result = gdb.execute ("info auto-load python-scripts ^" + re.escape(argv[0]) + "$", to_string=True)

        # Loaded  Script
        # Yes     gdb_load_rust_pretty_printers.py
        #         full name: /path/to/gdb_load_rust_pretty_printers.py
        lines = result.split("\n")
        for line in lines:

            # Skip "No auto-load scripts matching ...". It looks like an entry, but isn't the script's name.
            columns = re.search(r"^(Yes|No)\s+(.*?)\s*$", line)
            if columns and columns.group(2) == argv[0]:
                scriptmeta = {}
                scriptmeta["name"]   = columns.group(2)
                scriptmeta["loaded"] = columns.group(1)

                scriptentries.append(scriptmeta)
                continue

            columns = re.search(r"^\s+full name: (.*)$", line)
            if columns and scriptentries:
                scriptentries[-1]["fullname"] = columns.group(1)

        return { "auto-load-scripts": scriptentries}

MIInfoAutoLoadPythonScripts("-info-auto-load-python-scripts")

