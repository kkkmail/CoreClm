// The CLM version ring, on the Softellect (STL) pattern (STL: PreBuild/IncrementBuildNumber.fsx).
//
//   dotnet fsi PreBuild/IncrementBuildNumber.fsx        // bump the CLM build counter
//   dotnet fsi PreBuild/IncrementBuildNumber.fsx stl    // re-pin to the newest STL in ../Packages
//
// Two files hold every version this repository is built from, and THESE ARE ALL THIS SCRIPT WRITES:
//
//   CoreClm/Primitives/ClmAppVersion.fs   the CLM family's MajorVersion, MinorVersion and ClmBuildNumber literals
//   CoreClm/ClmBuildInfo.ps1              the PowerShell mirror the root Directory.Build.props reads every
//                                         <Version> and every Softellect.* pin from
//
// The CLM family version is <major>.<minor>.<stl-slow-ring-build>.<clm-build>: the third slot names the STL slow
// ring the build is compiled against (a compatibility assertion, as in STL's Bird, VPN, VNC and DP families).
//
// A bump is asked for by DELETING CoreClm/.clm-version-update-lock and taken by this command; it skips while the lock
// exists and re-creates it after bumping. No build runs this script: the root Directory.Build.targets refuses to
// compile while the lock is missing (BUMPPENDING), since a bump taken inside a build would hand the projects
// evaluated before it one version and those after it another.
//
// A re-pin (`stl`) finds the newest STL slow ring in the repo-sibling feed ../Packages and the newest STL DP family
// built against that same slow ring, checks every Softellect.* package the root Directory.Build.targets names is in the
// feed at that version, and then writes both pins, stamps the third slot and RESETS the CLM counter to 1 - as an STL
// system bump resets every STL family. It does not consult the lock: it is a command of its own.
//
// A FAMILY change - clmFamilyMajor / clmFamilyMinor below no longer match the literals stamped in ClmAppVersion.fs -
// is taken by the bump command, and it too RESETS the CLM counter to 1 (8.0.161.1, not 8.0.161.2): a new family starts
// its own count. Change the two literals, delete the lock, run the bump.

open System
open System.IO
open System.Text.RegularExpressions

/// The CLM FAMILY version, <major>.<minor>. THIS SCRIPT IS THE ONE PLACE IT LIVES: these are the only values a human
/// chooses, and the script stamps them into ClmAppVersion.fs and the mirror. Major is 8 (operator ruling 2026-12-05:
/// the .NET 10 / STL-package generation). It is NOT the 7 of the data identity (VersionInfo, clm705_01), which moves
/// only when the stored data does.
[<Literal>]
let clmFamilyMajor = 8

[<Literal>]
let clmFamilyMinor = 0

let repoRoot = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, ".."))
let appVersionPath = Path.Combine(repoRoot, "CoreClm", "Primitives", "ClmAppVersion.fs")
let mirrorPath = Path.Combine(repoRoot, "CoreClm", "ClmBuildInfo.ps1")
let lockPath = Path.Combine(repoRoot, "CoreClm", ".clm-version-update-lock")
let targetsPath = Path.Combine(repoRoot, "Directory.Build.targets")
let feedPath = Path.GetFullPath(Path.Combine(repoRoot, "..", "Packages"))

let fail (message : string) : 'T =
    eprintfn $"ERROR: %s{message}"
    exit 1

/// Reads a file without touching its byte-order mark or line endings, so a stamp changes only the digits it means to.
let readText (path : string) = File.ReadAllText path

let writeText (path : string) (text : string) =
    let hasBom = File.ReadAllBytes(path) |> fun b -> b.Length >= 3 && b[0] = 0xEFuy && b[1] = 0xBBuy && b[2] = 0xBFuy
    File.WriteAllText(path, text, Text.UTF8Encoding(hasBom))

/// Replaces the value captured by group 1 of the one match of `pattern` in `text`, or fails naming `what`.
let replaceOne (what : string) (pattern : string) (value : string) (text : string) =
    let m = Regex.Match(text, pattern)

    if not m.Success then fail $"Could not find {what}."
    else text.Substring(0, m.Groups[1].Index) + value + text.Substring(m.Groups[1].Index + m.Groups[1].Length)

let readMirror (name : string) : string =
    let m = Regex.Match(readText mirrorPath, $"\\$global:{name}\\s*=\\s*\"(\\d+(?:\\.\\d+){{3}})\"")
    if m.Success then m.Groups[1].Value else fail $"No four-part {name} in {mirrorPath}."

let readLiteral (name : string) : int =
    let m = Regex.Match(readText appVersionPath, $@"let\s+{name}\s*=\s*(\d+)")
    if m.Success then int m.Groups[1].Value else fail $"No {name} literal in {appVersionPath}."

let readCounter () : int = readLiteral "ClmBuildNumber"

/// The family stamped in ClmAppVersion.fs, <major>.<minor>, to compare with the one declared above.
let stampedFamily () =
    let major, minor = readLiteral "MajorVersion", readLiteral "MinorVersion"
    $"%d{major}.%d{minor}"

/// The fourth slot of an STL slow ring version, which a family names as its third.
let slowRingBuild (slowRing : string) = slowRing.Split('.')[3]

/// Writes the counter file and the mirror together: they must never disagree (CLMVERSION).
let stamp (slowRing : string) (dpFamily : string) (clmBuild : int) =
    let clmVersion = $"%d{clmFamilyMajor}.%d{clmFamilyMinor}.{slowRingBuild slowRing}.%d{clmBuild}"

    readText appVersionPath
    |> replaceOne "the MajorVersion literal" @"let\s+MajorVersion\s*=\s*(\d+)" (string clmFamilyMajor)
    |> replaceOne "the MinorVersion literal" @"let\s+MinorVersion\s*=\s*(\d+)" (string clmFamilyMinor)
    |> replaceOne "the ClmBuildNumber literal" @"let\s+ClmBuildNumber\s*=\s*(\d+)" (string clmBuild)
    |> writeText appVersionPath

    let mirrorValue name = $"\\$global:{name}\\s*=\\s*\"([^\"]*)\""

    readText mirrorPath
    |> replaceOne "clmBuildNumber" (mirrorValue "clmBuildNumber") clmVersion
    |> replaceOne "softellectBuildNumber" (mirrorValue "softellectBuildNumber") slowRing
    |> replaceOne "softellectDpBuildNumber" (mirrorValue "softellectDpBuildNumber") dpFamily
    |> writeText mirrorPath

    printfn $"CLM family : {clmVersion}"
    printfn $"STL slow   : {slowRing}"
    printfn $"STL DP     : {dpFamily}"

// ---------------------------------------------------------------------------------------------------------------------
// The feed.
// ---------------------------------------------------------------------------------------------------------------------

/// Every version of one package id the feed holds, highest first.
let feedVersions (packageId : string) : Version list =
    if not (Directory.Exists feedPath) then fail $"The local feed {feedPath} does not exist."

    let rx = Regex($"^{Regex.Escape packageId}\\.(\\d+\\.\\d+\\.\\d+\\.\\d+)\\.nupkg$", RegexOptions.IgnoreCase)

    Directory.GetFiles(feedPath, $"{packageId}.*.nupkg")
    |> Array.choose (fun f -> let m = rx.Match(Path.GetFileName f) in if m.Success then Some (Version m.Groups[1].Value) else None)
    |> Array.sortDescending
    |> List.ofArray

/// The Softellect.* ids the root Directory.Build.targets pins to a ring property, by ring.
let pinnedIds (ringProperty : string) : string list =
    Regex.Matches(readText targetsPath, $"<PackageVersion Include=\"(Softellect\\.[^\"]+)\" Version=\"\\$\\({ringProperty}\\)\"")
    |> Seq.map (fun m -> m.Groups[1].Value)
    |> List.ofSeq

let joinIds (ids : string list) = String.Join(", ", ids)

let repin () =
    let slowIds = pinnedIds "SoftellectSlowRingVersion"
    let dpIds = pinnedIds "SoftellectDpVersion"

    if slowIds.IsEmpty || dpIds.IsEmpty then fail $"No Softellect.* pins found in {targetsPath}."

    // The newest slow ring every pinned slow-ring package is in the feed at.
    let slowRing =
        feedVersions "Softellect.Sys"
        |> List.tryFind (fun v -> slowIds |> List.forall (fun id -> feedVersions id |> List.contains v))
        |> Option.defaultWith (fun () -> fail $"No STL slow ring in {feedPath} holds all of: {joinIds slowIds}.")

    // The newest DP family built against that slow ring (its third slot names the slow ring's build).
    let dpFamily =
        feedVersions "Softellect.DistributedProcessing.Core"
        |> List.filter (fun v -> v.Build = slowRing.Revision)
        |> List.tryFind (fun v -> dpIds |> List.forall (fun id -> feedVersions id |> List.contains v))
        |> Option.defaultWith (fun () -> fail $"No STL DP family built against slow ring {slowRing} holds all of: {joinIds dpIds}. Pack it in STL first (Apps/DistrProc/scripts/Pack-DpPackages.ps1).")

    let currentSlow, currentDp = readMirror "softellectBuildNumber", readMirror "softellectDpBuildNumber"

    if currentSlow = string slowRing && currentDp = string dpFamily then
        printfn $"Already pinned to the newest STL in the feed: slow ring {currentSlow}, DP family {currentDp}. Nothing written."
    else
        printfn $"Re-pinning STL: slow ring {currentSlow} -> {slowRing}, DP family {currentDp} -> {dpFamily}; the CLM counter resets to 1."
        stamp (string slowRing) (string dpFamily) 1

let bump () =
    if File.Exists lockPath then
        printfn $"{lockPath} exists, so no CLM bump was asked for. Delete it to ask for one."
    else
        let slowRing, dpFamily = readMirror "softellectBuildNumber", readMirror "softellectDpBuildNumber"
        let declared, stamped = $"%d{clmFamilyMajor}.%d{clmFamilyMinor}", stampedFamily ()
        let next = if declared = stamped then readCounter () + 1 else 1
        stamp slowRing dpFamily next
        File.WriteAllText(lockPath, DateTime.Now.ToString("o"))

        if declared = stamped then printfn $"CLM build number incremented to %d{next}; {lockPath} re-created."
        else printfn $"CLM family {stamped} -> {declared}: the CLM counter resets to 1; {lockPath} re-created."

match fsi.CommandLineArgs |> Array.skip 1 |> Array.map (fun a -> a.ToLowerInvariant()) with
| [||] -> bump ()
| [| "stl" |] -> repin ()
| other -> fail $"""Unknown arguments '{String.Join(" ", other)}'. Usage: dotnet fsi PreBuild/IncrementBuildNumber.fsx [stl]"""
