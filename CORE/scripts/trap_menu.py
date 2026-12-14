#!/usr/bin/env python3
"""Name the menu items in the two "menu" rows of the firmware's trap screen
(M2M/firmware/fw/trapinfo.c). The eight words hold one bit per menu line of config.vhd,
line 0 in the lowest bit of the first word.

usage: trap_menu.py [--r3] [--config config.vhd] WORD WORD WORD WORD WORD WORD WORD WORD

  --r3      the trap screen's "core" row names an R3 board: its menu has no 16 MB REU
            (globals.vhd's C_MENU_R3_DROP)
  --config  the config.vhd of the core that trapped, if not this tree's; for a release:
            git show V2.0:CORE/vhdl/config.vhd

Prints every menu line: [x] on, [ ] off, and ! where that is not the default.
"""
import os
import re
import sys

STRUCTURE = {"OPTM_G_TEXT", "OPTM_G_HEADLINE", "OPTM_G_LINE", "OPTM_G_SUBMENU", "OPTM_G_START",
             "OPTM_G_CLOSE", "OPTM_G_STDSEL", "OPTM_G_SINGLESEL"}


def code_and_strings(text):
    """VHDL without its comments: (code with the strings blanked, the strings in order)."""
    code, strings = [], []
    for line in text.splitlines():
        out, i = "", 0
        while i < len(line):
            if line[i] == '"':
                j = line.index('"', i + 1)
                strings.append((len("\n".join(code)) + 1 + len(out) if code else len(out), line[i + 1:j]))
                out += " " * (j - i + 1)
                i = j + 1
            elif line.startswith("--", i):
                break
            else:
                out += line[i]
                i += 1
        code.append(out)
    return "\n".join(code), strings


def constant(code, names):
    """Where the first of these constants' value starts and ends (its semicolon)."""
    for name in names:
        m = re.search(r"\bconstant\s+%s\b[^;]*?:=" % name, code)
        if m:
            return m.end(), code.index(";", m.end())
    sys.exit("no %s in the config" % " or ".join(names))


def number(text, name):
    m = re.search(r"\bconstant\s+%s\s*:\s*natural\s*:=\s*(\d+)" % name, text)
    return int(m.group(1)) if m else None


args = sys.argv[1:]
r3 = "--r3" in args
if r3:
    args.remove("--r3")
here = os.path.dirname(os.path.abspath(__file__))
config = os.path.join(here, "..", "vhdl", "config.vhd")
if "--config" in args:
    i = args.index("--config")
    config = args[i + 1]
    del args[i:i + 2]
if len(args) != 8:
    sys.exit(__doc__)
bits = 0
for n, word in enumerate(args):
    bits |= int(word, 16) << (32 * n)

code, strings = code_and_strings(open(config).read())
a, b = constant(code, ["OPTM_ITEMS_ALL", "OPTM_ITEMS"])
items = "".join(s for pos, s in strings if a <= pos < b).split("\\n")[:-1]
a, b = constant(code, ["OPTM_GROUPS_ALL", "OPTM_GROUPS"])
groups = [set(re.findall(r"\w+", g)) for g in code[code.index("(", a) + 1:code.rindex(")", a, b)].split(",")]
if len(items) != len(groups):
    sys.exit("%d menu lines, but %d groups: can't read this config" % (len(items), len(groups)))

if r3:
    globals_vhd = open(os.path.join(os.path.dirname(config), "globals.vhd")).read()
    first, count = number(globals_vhd, "C_MENU_REU_16M"), number(globals_vhd, "C_MENU_R3_DROP")
    if first is None or count is None:
        sys.exit("no C_MENU_REU_16M and C_MENU_R3_DROP in globals.vhd next to the config")
    del items[first:first + count], groups[first:first + count]

changed = 0
for n, (item, group) in enumerate(zip(items, groups)):
    on = bits >> n & 1
    if group - STRUCTURE:                        # a setting, or a file's line
        differs = on != ("OPTM_G_STDSEL" in group)
        changed += differs
        print("%3d [%s]%s%s" % (n, "x" if on else " ", "!" if differs else " ", item))
    elif item.strip():
        print("%3d     %s%s" % (n, item, "   (bit set)" if on else ""))
if bits >> len(items):
    print("bits set past the menu's %d lines: another config?" % len(items))
print("%d lines differ from the defaults" % changed)
