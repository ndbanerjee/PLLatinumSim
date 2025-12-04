# PLLatinum Sim
PLLatinum Sim is a PLL loop filter, phase noise, lock time, and spur simulation tool developed by Texas Instruments Clocks and Timing group to aid in evaluation and design with TI PLLs and clock buffer products. The final outputs from the build process are the application binary `TIPLLatinumSim.exe` and an XML database file `PLLatinumSimDevices.xml`, to be located in the same directory.

## Tools to Build from Source
We develop PLLatinum Sim with Visual Studio. PLLatinum Sim is also licensed under OSI-recognized MPL-2.0, implying users or organizations seeking to contribute to the project may use the Community edition to compile and debug the software. Developers are advised to consult the Visual Studio licensing terms before proceeding, particularly for non-contributing usage, as the license terms for Visual Studio may change.

### Visual Studio
In the Visual Studio Installer, select the `.NET desktop development` workload. This will install the Visual Basic language tools and GUI visualisation utilities used for PLLatinum Sim development. Microsoft frequently changes the composition of this workload, so you may want to scrutinize the optional inclusions in the workload and remove things that are obviously unnecessary (e.g. ML.NET Model Builder, GitHub Copilot).

Under individual components, you should also ensure that the following options are selected (some may be automatically selected by the choice of workload):
- `.NET Framework 4.8 SDK`
- `.NET Framework 4.8 Targeting Pack`
- `C# and Visual Basic`
- `C# and Visual Basic Roslyn Compilers`
- `MSBuild`

### Visual Studio Extensions
Optional, but highly recommended: License Header Manager prepends MPL 2.0 license headers to all files. This is useful for ensuring generated code is properly licensed.

### Python
We include an optional python script to modify the assembly versions of the source files. This is not required to build the software, and is merely a convenience. The script is pure python and should run on any recent python version (≥ 3.8).

## Build from Command Line
The command line invocation we typically use to build PLLatinum Sim can be found below.

    msbuild.exe "TI PLLatinum Sim.sln" /t:Build /p:Configuration=Release /p:WarningLevel=1

## Contributing
`git.ti.com` is a read-only mirror of internal repositories. For contributors, we recommend first mirroring the repository to another platform (e.g. GitHub) and commit bugfixes or improvements to this platform; then reach out via e2e.ti.com.