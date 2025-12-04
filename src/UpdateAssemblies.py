# UpdateAssemblies.py - updates assemblies in relevant files (slightly less 
# annoying than doing it by hand).

# Any copyright is dedicated to the Public Domain.
# https://creativecommons.org/publicdomain/zero/1.0/

import re
from pathlib import Path

def GetVersion(fileName: Path):
    with open(fileName, 'r') as f:
        s = f.read()
    match = re.search(r"\d+\.\d+\.\d+(\.\d+)?", s)
    print(f"{fileName} version: {match.group(0) if match is not None else '<not found>'}")
    return match

def RequestNewVersion():
    print()
    print("Enter either a 3-field version (e.g. 1.6.9) or a 4-field version (1.6.9.0).")
    print("- 3-field 'x.y.z'   is auto-expanded to  'x.y.z.0'.")
    print()
    matchNewVersion = None
    while matchNewVersion is None:
        newVersion = input("Update files to new version > ")
        matchNewVersion = re.search(r"\d+\.\d+\.\d+(\.\d+)?", newVersion)
        if matchNewVersion is None:
            print("  Not a valid version string, try again (ctrl-c to abort)\n")
    newVersion = matchNewVersion.group(0)
    if matchNewVersion.groups()[0] is None:
        newVersion += '.0'
    print(f"Updating to version {newVersion}")
    return newVersion

def ReplaceVersion(fileName: Path, oldMatch: re.Match, newVersion: str):
    oldVersion = oldMatch.group(0)
    with open(fileName, 'w') as f:
        f.write(oldMatch.string.replace(oldVersion, newVersion))
    print(f"Updated {fileName} from {oldVersion} to {newVersion}")

if __name__ == '__main__':
    files = [Path(x).resolve()
             for x in (
                 'PLLatinum Sim\\PLLatinumSim.vbProj',
                 'PLLatinum Sim\\My Project\\AssemblyInfo.vb')]
    matches = dict()
    for file in files:
        matches[file] = GetVersion(file)
    newVersion = RequestNewVersion()
    for file in files:
        ReplaceVersion(file, matches[file], newVersion)
    _ = input("Done. Press Enter to continue.")
