# CoreClm

F# models of chiral symmetry breaking (CLM) and the Fredholm / Poisson ee * inf model, with their distributed-run
heads. CLM is built on the Softellect (STL) libraries, which it takes as NuGet packages.

This file is the authoritative instruction file for the repository. `CLAUDE.md` imports it; keep every rule here.

## Layout

- `CoreClm/CoreClm.slnx` - the solution. Every buildable project lives under `CoreClm/`. (`CoreClm.sln` lists the
  same projects for older tools.) Projects outside the solution (`GenericOdeSolver*`, `OdeSolver`, `MessagingService*`,
  `WorkerNode*`) are the legacy tree STL's distributed processing replaced; they are not built.
- `CoreClm/Clm.Db` - the database seam, in C#: EF Core on SQL Server, one method of `ClmStore` per query or write.
  `CoreClm/DbData` is the F# above it.
- `Sql/ContGen`, `Sql/WrkNode` - the database scripts (`-build.bat` concatenates them). They are the only source of the
  schema: `Clm.Db` has no migrations and creates nothing.
- `Math/` - Wolfram notebooks and packages the chart output loads.
- `PreBuild/IncrementBuildNumber.fsx` - the version command (below).
- `Elevation/Run-ElevationGate.ps1`, `.elevation-analyzers.json` - the elevation gate and its settings (below).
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
- **No build needs a database.** Keep it so: no type provider. A new query or write is a method of `ClmStore` in
  `CoreClm/Clm.Db`, called from `DbData`. `clm705_01` is needed only at run time, by `ContGenService`, `ContGenAdm`,
  `ClmDefaults` and `ClmTests`.

## Packages: one version source, none in the projects

- **No project file carries a version number.** Every `PackageReference` is version-less; the root
  `Directory.Build.targets` declares one `PackageVersion` per package and applies it. Add a package there first.
- **STL comes from the sibling `../Packages` feed.** `nuget.config` maps every `Softellect.*` id to it
  (`Softellect.OdePackInterop` to nuget.org as well: whichever has the pinned version). Two STL rings are pinned:
  - the slow ring, `$(SoftellectSlowRingVersion)` (`Softellect.Sys`, `Messaging`, `Wcf`, `Math`, `Analytics`,
    `MessagingService`, and `Analyzers`, which only the elevation gate reads), versioned `<fsharp-core>.<build>`;
  - the DP family, `$(SoftellectDpVersion)` (`Softellect.DistributedProcessing.*`), versioned
    `<major>.<minor>.<slow-ring-build>.<dp-build>`.
- Third-party versions follow STL's own `Directory.Build.targets`: STL's packages depend on them, so a lower version is
  a downgrade (NU1605) and a different one is an untested combination.
- Never turn a `Softellect.*` `PackageReference` into a `ProjectReference`, and never edit STL from here. When STL drops
  a helper CLM still needs, re-home it in CLM beside its consumer, with a comment naming what it replaces.

## Versions

CLM's version is `<FSharp.Core version>.<clm-build>`, the scheme of STL's slow ring (operator ruling 2026-12-23, STL
`specs/0256/.manual/011`; it replaces the 8.0 family). Every assembly carries it. The prefix is derived
from the pinned STL slow ring, never chosen, and the counter only goes up: nothing resets it.

- **One source.** `CoreClm/ClmBuildInfo.ps1` holds the CLM version and both STL pins; the root
  `Directory.Build.props` reads `$(ClmVersion)`, `$(SoftellectSlowRingVersion)` and `$(SoftellectDpVersion)` out of
  it. `CoreClm/Primitives/ClmAppVersion.fs` holds the same CLM version as F# literals (`ClmAppVersion.clmVersion`).
  `PreBuild/IncrementBuildNumber.fsx` writes both files; never edit either by hand.
- **Bump the CLM counter:** delete `CoreClm/.clm-version-update-lock`, then `dotnet fsi PreBuild/IncrementBuildNumber.fsx`.
  A build never bumps: while the lock is missing every project refuses to compile (`BUMPPENDING`).
- **Move to the newest STL:** `dotnet fsi PreBuild/IncrementBuildNumber.fsx stl`. It pins the newest slow ring in
  `../Packages` that holds every pinned id, and the newest DP family built against that same ring, takes the prefix
  from that slow ring and adds one to the CLM counter. Then build with `-restore`.
- **The build checks it** (root `Directory.Build.targets`, an `InitialTarget`, so restore fails too):
  `CLMVERSION` - a version could not be read, the mirror and `ClmAppVersion.fs` disagree, or the version does not start
  with the FSharp.Core version; `CLMSTLRING` - the DP pin names another STL slow ring than the one pinned.
- `Primitives.VersionInfo.VersionNumberValue` (`7.0.5.01`) is NOT this version: it is the data identity that names
  the database and working folders (`clm705_01`), and moves only when stored data does.

## Elevated types (the ELEV rules)

The rules are STL's: `C:/GitHub/Softellect/AGENTS.md`, "Elevate every primitive", with the reasons and the fixes. In
short, a bare primitive appears only on the line that reads or writes a file, a column, a wire or a third-party API.

- **Numbers (R4, operator, 2026-12-22): large arrays and inner loops stay raw, everything else is elevated.** A type
  whose fields or generic arguments are bulk numbers (a vector, a matrix, a sparse array, a tabulated series) keeps them
  raw and carries `[<NumericCarrier("<why>")>]`. A scalar with a meaning, a count, an index or a small tuple is a type.
  The test: a value stays raw only when wrapping it costs a conversion inside a kernel loop or a copy of a large array.
- Look for an existing type first: `ClmSys/ModelPrimitives.fs` and `ClmSys/DistributionData.fs` hold the shared ones.
- Never silence a finding: no exclusion, no false mark. Fix the code.
- **`Model` is out (R5, operator, 2026-12-22): "DO NOT touch the generated model. It MUST BE excluded from ELEV."** Nobody
  edits `CoreClm/Model/ModelData.fs`; `ClmGenerator` writes it, and that text keeps its form. The library types it fills
  hold plain values, each marked `[<ElevationBoundary(nameof ContractBoundary, "...")>]` on the field; the mark is on the
  type only where a field is a bare number or text, or in a union, because ELEV003 reads no mark on a field. Other code
  goes through their typed `create` and reader methods. The readers are methods because Json.NET stores public properties.
- **The ContGen administration wire** is `ContGenServiceInfo/ContGenWcfCarrier.fs`, the only `[<WireCarrier>]` here: the
  WCF contract, the calls on it and the service side. Its public functions speak elevated types; everything else uses them.
- **The gate**, after the solution build (the analyzer reads built references):
  `pwsh -NoProfile -File Elevation/Run-ElevationGate.ps1`, or `-Project Clm,ClmSys` for some of the projects. It ends
  with one `ELEV-GATE: OK` or `ELEV-GATE: FAILED` line. ELEV004 and the `ELEVnnnT` codes are counted, not enforced.
- **State, 2026-12-23: no enforced finding; the gate is OK.** It judges 25 of the 26 F# projects of `CoreClm.slnx`: every
  one but `Model`, which is out by the operator's ruling above. Keep it so. `Clm.Db` is C#, which the analyzers do not
  read. A project that does not type check under the analyzer fails the gate on purpose, because "no findings" would be
  untrue of it; a type provider that opens a database did that to `DbData`.

## Tests

xunit v3 on Microsoft.Testing.Platform (`global.json` `test.runner`). Run from the test project's folder over the
Release x64 build:

```
dotnet test --no-build -c Release -p:Platform=x64 --filter-method "<Namespace>.<Class>.*"
```

- `FredholmSolverTests` - the Fredholm / Poisson solver (`PrimitivesTests`, `ModelStringTests`, `OdeTests`,
  `PoissonGeneratorTests`, `PoissonTests`). `OdeTests` needs the native OdePack interop.
- `ClmTests` - `ModelTests` loads model data out of `clm705_01`: an integration suite that needs the database at run
  time. `ContGenWcfTests` runs the two ends of the ContGen wire against each other on loopback, with no database.

## Gates (ASG)

`.gates/` holds the catalog; each group's `.gates-md` says what it covers:

| gate | kind | covers |
|---|---|---|
| `repo/clm-solution-build` | build | the whole solution; the only build of the heads and of the build infrastructure |
| `clm/clm-test-build` | build | `ClmTests` with `Clm`, `ContGenServiceInfo`, `Model`, `DbData`, `Clm.Db`, `ClmSys`, `Primitives` |
| `clm/clm-tests` | verify (integration) | `ClmTests`, by class |
| `fredholm/fredholm-test-build` | build | `FredholmSolverTests` with `FredholmSolver`, `Analytics`, `Clm`, `ClmSys`, `Primitives` |
| `fredholm/fredholm-unit` | verify (unit) | `FredholmSolverTests`, by class |

Inside an arc no whole filterable suite runs; whole suites are the operator's manual runs. The ASG census
(`.specrc` `census.regenerate`) captures `CoreClm/CoreClm.slnx` Release x64 and lists the two suites. Of the gates only
`clm/clm-tests` needs the database, for `ModelTests`.
