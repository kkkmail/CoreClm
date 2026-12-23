namespace Primitives

/// CLM's own version, on the scheme of STL's slow ring (STL: `Sys/BuildInfo.fs`; operator ruling 2026-12-23, STL
/// specs/0256/.manual/011): `<FSharp.Core version>.<build>`, one number for every assembly of this repository.
///
/// The literals below are NOT hand-set: `PreBuild/IncrementBuildNumber.fsx` stamps them, and writes the same
/// version into `CoreClm/ClmBuildInfo.ps1`, the mirror the root `Directory.Build.props` reads every assembly's
/// `<Version>` from.
///
/// This is NOT `VersionInfo.VersionNumberValue`: that one is the data identity (database and working-folder
/// names, `clm705_01`) and moves only when the stored data does. Do not tie either one to the other.
module ClmAppVersion =

    /// The `FSharp.Core` version CLM is built with, which the pinned STL slow ring decides. Named for CLM, since
    /// `Softellect.Sys.BuildInfo` declares `VersionPrefix` and `BuildNumber`.
    [<Literal>]
    let ClmVersionPrefix = "10.1.405"

    /// The CLM build number. Every bump and every move to a newer STL adds one; nothing ever resets it.
    [<Literal>]
    let ClmBuildNumber = 3


    /// A CLM version as displayed, `10.1.405.3`.
    type ClmAppVersionText =
        | ClmAppVersionText of string

        member this.value = let (ClmAppVersionText v) = this in v


    /// The whole version, and the value every CLM head logs at start-up.
    let clmVersion : ClmAppVersionText = ClmAppVersionText $"{ClmVersionPrefix}.{ClmBuildNumber}"
