namespace Primitives

open Softellect.Sys

/// The CLM family's own version identity, on the pattern of the Softellect (STL) families
/// (`Vnc/Core/VncAppVersion.fs`, `Vpn/Core/VpnAppVersion.fs`, `Apps/DistrProc/DpAppVersion.fs`).
///
/// CLM moves without an STL bump, so it carries a counter of its own; the third slot names the STL slow ring
/// it was compiled against - `BuildInfo.BuildNumber` of the `Softellect.Sys` package this build pins. That slot is
/// a compatibility assertion: a CLM build naming another STL ring was compiled against different bits.
///
/// The literals below are NOT hand-set: `PreBuild/IncrementBuildNumber.fsx` stamps them, and writes the same
/// version into `CoreClm/ClmBuildInfo.ps1`, the mirror the root `Directory.Build.props` reads every assembly's
/// `<Version>` from. A re-pin to a newer STL (`IncrementBuildNumber.fsx stl`) resets `ClmBuildNumber` to 1.
///
/// This is NOT `VersionInfo.VersionNumberValue`: that one is the data identity (database and working-folder
/// names, `clm705_01`) and moves only when the stored data does. Do not tie either one to the other.
module ClmAppVersion =

    /// The CLM FAMILY version, `<major>.<minor>`. Operator-owned: declared in `PreBuild/IncrementBuildNumber.fsx`
    /// and stamped here, never hand-edited. Major is 8 (the .NET 10 / STL-package generation); it is not the 7 of the
    /// data identity (`clm705_01`), which did not move.
    [<Literal>]
    let MajorVersion = 8

    [<Literal>]
    let MinorVersion = 0

    /// The CLM build number - incremented by `IncrementBuildNumber.fsx`, RESET TO 1 by a re-pin to a newer STL
    /// slow ring and by a change of the family above. Named for its family, since `Softellect.Sys.BuildInfo` declares `BuildNumber`.
    [<Literal>]
    let ClmBuildNumber = 1


    /// A CLM family version as displayed, `8.0.161.1`.
    type ClmAppVersionText =
        | ClmAppVersionText of string

        member this.value = let (ClmAppVersionText v) = this in v


    /// `8.0.161.1` - the whole family version, and the value every CLM head logs at start-up.
    let clmVersion : ClmAppVersionText = ClmAppVersionText $"{MajorVersion}.{MinorVersion}.{BuildInfo.BuildNumber}.{ClmBuildNumber}"
