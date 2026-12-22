# CoreClm

F# models of chiral symmetry breaking (CLM) and the Fredholm / Poisson ee * inf model, with their distributed-run
heads. CLM is built on the Softellect (STL) libraries, which it takes as NuGet packages.

This file is the authoritative instruction file for the repository. `CLAUDE.md` imports it; keep every rule here.

## Layout

- `CoreClm/CoreClm.slnx` - the solution. Every buildable project lives under `CoreClm/`. (`CoreClm.sln` lists the
  same projects for older tools.) Projects outside the solution (`GenericOdeSolver*`, `OdeSolver`, `MessagingService*`,
  `WorkerNode*`) are the legacy tree STL's distributed processing replaced; they are not built.
- `Sql/ContGen`, `Sql/WrkNode` - the database scripts (`-build.bat` concatenates them).
- `Math/` - Wolfram notebooks and packages the chart output loads.
- `PreBuild/IncrementBuildNumber.fsx` - the version command (below).
- `.specrc`, `.gates/`, `.actor-overrides/`, `.manual/` - the ASG target structures (data version 9, executability
  profile 1).

## Build

Standalone MSBuild, Release, x64, from the repository root:

```
"C:/Program Files/Microsoft Visual Studio/18/Community/MSBuild/Current/Bin/MSBuild.exe" CoreClm/CoreClm.slnx -restore -p:Configuration=Release -p:Platform=x64 -nologo -v:m
```

- .NET 10 (`global.json`: SDK 10.0.405, latest patch), F# with FSharp.Core derived from the pinned STL slow ring.
- **Release only, ever** (operator ruling 2026-12-05, as in STL). There is no Debug configuration: every build, test,
  pack and publish command passes `-p:Configuration=Release` (`-c Release`), never Debug, not even as a throwaway
  compile probe. No project declares a Debug `PropertyGroup` or a `<Configurations>` list, and both solutions declare
  Release only (`<BuildType Name="Release" />` in `CoreClm.slnx`) - never add Debug back. The root
  `Directory.Build.props` sets `<Configurations>Release</Configurations>` and defaults `$(Configuration)` to Release;
  the root `Directory.Build.targets` fails any other configuration with `RELEASEONLY` before anything else runs.
- The root `Directory.Build.props` defaults `$(Platform)` to x64 (`AnyCPU` is never a build configuration) and reads
  every version (below); the root `Directory.Build.targets` holds every package version and the version checks.
- **`DbData` compiles against a live database.** Its SQLProvider type providers open
  `Server=localhost;Database=clm705_01;Integrated Security=SSPI` at compile time, so the account that builds needs a
  login on that database (`EXECUTE` and `VIEW DEFINITION` included). For the restricted agent account that is a
  `databases` entry in `claude-agent.yolo`, applied by the operator. Without it, `DbData` and every project above it
  (`Model`, `ServiceProxy`, `ContGen*`, `ClmDefaults`, `SolverRunner`, `ClmTests`) cannot compile.

## Packages: one version source, none in the projects

- **No project file carries a version number.** Every `PackageReference` is version-less; the root
  `Directory.Build.targets` declares one `PackageVersion` per package and applies it. Add a package there first.
- **STL comes from the sibling `../Packages` feed.** `nuget.config` maps every `Softellect.*` id to it
  (`Softellect.OdePackInterop` to nuget.org as well: whichever has the pinned version). Two STL rings are pinned:
  - the slow ring, `$(SoftellectSlowRingVersion)` (`Softellect.Sys`, `Messaging`, `Wcf`, `Math`, `Analytics`,
    `MessagingService`), versioned `<fsharp-core>.<build>`;
  - the DP family, `$(SoftellectDpVersion)` (`Softellect.DistributedProcessing.*`), versioned
    `<major>.<minor>.<slow-ring-build>.<dp-build>`.
- Third-party versions follow STL's own `Directory.Build.targets`: STL's packages depend on them, so a lower version is
  a downgrade (NU1605) and a different one is an untested combination.
- Never turn a `Softellect.*` `PackageReference` into a `ProjectReference`, and never edit STL from here. When STL drops
  a helper CLM still needs, re-home it in CLM beside its consumer, with a comment naming what it replaces.

## Versions

The CLM family version is `<major>.<minor>.<stl-slow-ring-build>.<clm-build>`, on the pattern of STL's Bird, VPN, VNC
and DP families: the third slot names the STL slow ring CLM is compiled against. Every assembly carries it. The family
is 8.0 (operator ruling 2026-12-05).

- **One source.** `CoreClm/ClmBuildInfo.ps1` holds the CLM version and both STL pins; the root
  `Directory.Build.props` reads `$(ClmVersion)`, `$(SoftellectSlowRingVersion)` and `$(SoftellectDpVersion)` out of
  it. `CoreClm/Primitives/ClmAppVersion.fs` holds the same CLM version as F# literals (`ClmAppVersion.clmVersion`).
  `PreBuild/IncrementBuildNumber.fsx` writes both files; never edit either by hand.
- **Bump the CLM counter:** delete `CoreClm/.clm-version-update-lock`, then `dotnet fsi PreBuild/IncrementBuildNumber.fsx`.
  A build never bumps: while the lock is missing every project refuses to compile (`BUMPPENDING`).
- **Change the family** (`<major>.<minor>`): the operator sets `clmFamilyMajor` / `clmFamilyMinor` in
  `PreBuild/IncrementBuildNumber.fsx`, deletes the lock and runs the bump; a family change resets the counter to 1.
- **Move to the newest STL:** `dotnet fsi PreBuild/IncrementBuildNumber.fsx stl`. It pins the newest slow ring in
  `../Packages` that holds every pinned id, and the newest DP family built against that same ring, then resets the CLM
  counter to 1 (as an STL system bump resets STL's families). Then build with `-restore`.
- **The build checks it** (root `Directory.Build.targets`, an `InitialTarget`, so restore fails too):
  `CLMVERSION` - a version could not be read, or the mirror and `ClmAppVersion.fs` disagree; `CLMSTLRING` - the CLM
  family or the DP pin names another STL slow ring than the one pinned.
- `Primitives.VersionInfo.VersionNumberValue` (`7.0.5.01`) is NOT this version: it is the data identity that names
  the database and working folders (`clm705_01`), and moves only when stored data does. The family moving to 8 did
  not move it.

## Tests

xunit v3 on Microsoft.Testing.Platform (`global.json` `test.runner`). Run from the test project's folder over the
Release x64 build:

```
dotnet test --no-build -c Release -p:Platform=x64 --filter-method "<Namespace>.<Class>.*"
```

- `FredholmSolverTests` - the Fredholm / Poisson solver (`PrimitivesTests`, `ModelStringTests`, `OdeTests`,
  `PoissonGeneratorTests`, `PoissonTests`). `OdeTests` needs the native OdePack interop.
- `ClmTests` - loads model data out of `clm705_01`: an integration suite that needs the database at run time.

## Gates (ASG)

`.gates/` holds the catalog; each group's `.gates-md` says what it covers:

| gate | kind | covers |
|---|---|---|
| `repo/clm-solution-build` | build | the whole solution; the only build of the heads and of the build infrastructure |
| `clm/clm-test-build` | build | `ClmTests` with `Clm`, `Model`, `DbData`, `ClmSys`, `Primitives` |
| `clm/clm-tests` | verify (integration) | `ClmTests`, by class |
| `fredholm/fredholm-test-build` | build | `FredholmSolverTests` with `FredholmSolver`, `Analytics`, `Clm`, `ClmSys`, `Primitives` |
| `fredholm/fredholm-unit` | verify (unit) | `FredholmSolverTests`, by class |

Inside an arc no whole filterable suite runs; whole suites are the operator's manual runs. The ASG census
(`.specrc` `census.regenerate`) captures `CoreClm/CoreClm.slnx` Release x64 and lists the two suites; since it compiles
`DbData`, it needs the database login too.
