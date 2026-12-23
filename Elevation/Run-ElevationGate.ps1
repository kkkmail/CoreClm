#Requires -Version 7.6
<#
.SYNOPSIS
    Runs the Softellect elevation analyzers (the ELEV rules) over the projects of CoreClm/CoreClm.slnx.

.DESCRIPTION
    Build the solution first: the analyzer reads each project through its restored, built references.

    The rules are STL's Softellect.Analyzers at the version the root Directory.Build.targets names, taken out of
    ../Packages, run by the fsharp-analyzers CLI at the FSharp.Analyzers.SDK version that package depends on (the CLI
    skips an analyzer built on another version, and then reports nothing). Both are kept under Elevation/bin, which git
    ignores, with the reports of the last run in Elevation/bin/reports. What the rules apply to is the root
    .elevation-analyzers.json.

    One project is not analyzed: Model, the source ClmGenerator writes, by the operator's ruling ($excluded below). Every
    run says so, and asking for it with -Project is an error. The configuration leaves the same assembly out.

    A project passes only when it was analyzed. No report (after one run more, alone) is a failure, and so is a project
    that did not type check under the analyzer: the CLI only warns of that, and the rules see nothing in such code.

    Every finding prints as "FAILED: <rule> <file>:<line> - <message>", and the run ends with exactly one
    "ELEV-GATE: OK ..." or "ELEV-GATE: FAILED ..." line. Exit code: 0 OK, 1 failed, 3 the gate itself broke.
    ELEV004 and the third-party namesakes (ELEVnnnT) are counted, not enforced, as in STL's gate.

.EXAMPLE
    pwsh -NoProfile -File Elevation/Run-ElevationGate.ps1

.EXAMPLE
    pwsh -NoProfile -File Elevation/Run-ElevationGate.ps1 -Project Clm,ClmSys
#>
[CmdletBinding()]
param(
    # Projects to analyze, by name. Default: every project of the solution but the excluded one.
    [string[]] $Project = @(),
    [string[]] $ExcludeRules = @('ELEV004'),
    # Analyzers at the same time. Each takes 2-7 GB.
    [ValidateRange(1, 4)] [int] $Throttle = 4
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

trap {
    Write-Host "FAILED: the elevation gate crashed: $($_.Exception.Message)"
    Write-Host 'ELEV-GATE: FAILED - the gate did not complete'
    exit 3
}

$repoRoot = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path.Replace('\', '/')
$binRoot = "$repoRoot/Elevation/bin"
$env:DOTNET_CLI_UI_LANGUAGE = 'en'
# The CLI checks every file of a project at once; 8 processors bound its memory (STL spec 0233 .manual/008).
$env:DOTNET_PROCESSOR_COUNT = '8'

# --- the projects ------------------------------------------------------------------------------------------------
# Projects no rule judges, each with the operator's ruling. A line is added here by a ruling only.
$excluded = [ordered] @{
    Model = 'operator, 2026-12-22 (STL specs/0256/.manual/009 R5): "DO NOT touch the generated model. It MUST BE excluded from ELEV."'
}
$solution = "$repoRoot/CoreClm/CoreClm.slnx"
$all = @([regex]::Matches((Get-Content -LiteralPath $solution -Raw), 'Project Path="([^"]+\.fsproj)"') |
    ForEach-Object { "CoreClm/$($_.Groups[1].Value.Replace('\', '/'))" } | Sort-Object)
if ($all.Count -eq 0) { throw "no project was read from $solution" }
foreach ($name in $excluded.Keys) {
    if (@($all | Where-Object { [IO.Path]::GetFileNameWithoutExtension($_) -eq $name }).Count -ne 1) { throw "the excluded project '$name' is not in the solution" }
}
$judged = @($all | Where-Object { -not $excluded.Contains([IO.Path]::GetFileNameWithoutExtension($_)) })

# "-File" hands over "a,b" as one string.
$wanted = @($Project | ForEach-Object { $_ -split ',' } | ForEach-Object { $_.Trim() } | Where-Object { $_ })
foreach ($name in $wanted) {
    if ($excluded.Contains($name)) { throw "$name is not analyzed - $($excluded[$name])" }
    if (@($all | Where-Object { [IO.Path]::GetFileNameWithoutExtension($_) -eq $name }).Count -eq 0) { throw "the solution has no project '$name'" }
}
$targets = @($judged | Where-Object { $wanted.Count -eq 0 -or $wanted -contains [IO.Path]::GetFileNameWithoutExtension($_) })

# --- the analyzers, and the CLI that runs them -------------------------------------------------------------------
$evaluated = & dotnet msbuild "$repoRoot/$($all[0])" -getItem:PackageVersion -p:Configuration=Release -p:Platform=x64
if ($LASTEXITCODE -ne 0) { throw "the package versions of $($all[0]) could not be read: $($evaluated -join ' ')" }
$version = (($evaluated -join "`n" | ConvertFrom-Json).Items.PackageVersion | Where-Object Identity -eq 'Softellect.Analyzers').Version
if (-not $version) { throw 'the root Directory.Build.targets names no Softellect.Analyzers version' }

$package = "$binRoot/analyzers/$version"
$analyzers = "$package/lib/net10.0"
if (-not (Test-Path -LiteralPath "$analyzers/Softellect.Analyzers.dll")) {
    Expand-Archive -LiteralPath "$repoRoot/../Packages/Softellect.Analyzers.$version.nupkg" -DestinationPath $package -Force
}
[xml] $nuspec = Get-Content -LiteralPath "$package/Softellect.Analyzers.nuspec" -Raw
$sdk = ($nuspec.package.metadata.dependencies.group.dependency | Where-Object id -eq 'FSharp.Analyzers.SDK').version
if (-not $sdk) { throw "Softellect.Analyzers $version names no FSharp.Analyzers.SDK dependency" }

$cli = "$binRoot/tool/$sdk/fsharp-analyzers.exe"
if (-not (Test-Path -LiteralPath $cli)) {
    # STL's checkout keeps the same CLI for its own gate; taking it from there spares this account nuget.org.
    $sibling = "$repoRoot/../Softellect/Analyzers/bin/tool/$sdk/fsharp-analyzers.exe"
    if (Test-Path -LiteralPath $sibling) { $cli = (Resolve-Path -LiteralPath $sibling).Path }
    else {
        $output = & dotnet tool install fsharp-analyzers --version $sdk --tool-path "$binRoot/tool/$sdk" --configfile "$repoRoot/nuget.config" 2>&1
        if ($LASTEXITCODE -ne 0 -or -not (Test-Path -LiteralPath $cli)) { throw "fsharp-analyzers $sdk was not installed: $($output -join ' ')" }
    }
}
foreach ($name in $excluded.Keys) { Write-Host "ELEV-EXCLUDED: $name is not analyzed - $($excluded[$name])" }
Write-Host "ELEV-GATE: $($targets.Count) of $($judged.Count) project(s), Softellect.Analyzers $version, fsharp-analyzers $sdk [not enforced: $($ExcludeRules -join ', '), ELEVnnnT]"

# --- the runs ----------------------------------------------------------------------------------------------------
$reports = "$binRoot/reports"
if (Test-Path -LiteralPath $reports) { Remove-Item -LiteralPath $reports -Recurse -Force }
New-Item -ItemType Directory -Force -Path $reports | Out-Null

function Start-Analyzer([string] $rel) {
    $key = ($rel -replace '/', '_') -replace '\.fsproj$', ''
    $sarif = "$reports/$key.sarif"
    if (Test-Path -LiteralPath $sarif) { Remove-Item -LiteralPath $sarif -Force }
    $process = Start-Process -FilePath $cli -WorkingDirectory $repoRoot -NoNewWindow -PassThru -ArgumentList @(
            '--project', "`"$repoRoot/$rel`"", '--analyzers-path', "`"$analyzers`"", '-c', 'Release',
            '--property', 'Platform=x64', '--report', "`"$sarif`"", '--verbosity', 'n'
        ) -RedirectStandardOutput "$reports/$key.log" -RedirectStandardError "$reports/$key.err.log"
    $null = $process.Handle   # without it ExitCode is unreadable once the process is gone
    [pscustomobject]@{ Rel = $rel; Sarif = $sarif; Log = "$reports/$key.log"; Process = $process; Clock = [Diagnostics.Stopwatch]::StartNew() }
}

# $null when the run gave no usable report. 0 is clean, -2 is "diagnostics at error level"; anything else is a tool fault.
function Read-Analyzer($run) {
    $run.Process.WaitForExit()
    if ($run.Process.ExitCode -notin 0, -2 -or -not (Test-Path -LiteralPath $run.Sarif)) { return $null }
    try { $results = @((Get-Content -LiteralPath $run.Sarif -Raw | ConvertFrom-Json).runs[0].results | Where-Object { $_ }) } catch { return $null }
    [pscustomobject]@{
        Rel = $run.Rel; Results = $results; Seconds = [int] $run.Clock.Elapsed.TotalSeconds
        # Told by this line alone: the exit code is -2 here too, with --fail-on-type-errors or without it.
        TypeChecked = -not (Select-String -LiteralPath $run.Log -SimpleMatch 'did not type check' -Quiet)
    }
}

$outcomes = @(); $retry = @(); $running = @()
$queue = [Collections.Generic.Queue[string]]::new([string[]] $targets)
while ($queue.Count -gt 0 -or $running.Count -gt 0) {
    while ($queue.Count -gt 0 -and $running.Count -lt $Throttle) { $running += Start-Analyzer $queue.Dequeue() }
    Start-Sleep -Milliseconds 400
    $finished = @($running | Where-Object { $_.Process.HasExited })
    $running = @($running | Where-Object { $finished -notcontains $_ })
    foreach ($run in $finished) {
        $outcome = Read-Analyzer $run
        if ($null -eq $outcome) { $retry += $run.Rel } else { $outcomes += $outcome }
    }
}

# A report lost under memory pressure is the run's fault, not the project's: one run more, alone, tells the two apart.
$notAnalyzed = @()
foreach ($rel in $retry) {
    Write-Host "ELEV-RETRY: $rel gave no usable report; running it once more, alone"
    $run = Start-Analyzer $rel
    $outcome = Read-Analyzer $run
    if ($null -ne $outcome) { $outcomes += $outcome; continue }
    $notAnalyzed += $rel
    Write-Host "FAILED: $rel was not analyzed - no usable report, twice (exit $($run.Process.ExitCode)); see $reports"
}

# --- the verdict -------------------------------------------------------------------------------------------------
$enforced = @()
foreach ($outcome in ($outcomes | Sort-Object Rel)) {
    $mine = @($outcome.Results | Where-Object { $_.ruleId -notin $ExcludeRules -and $_.ruleId -notmatch '^ELEV\d+T$' })
    Write-Host "ELEV-PROJECT: $($outcome.Rel)  findings=$($mine.Count)  (not enforced: $($outcome.Results.Count - $mine.Count))  $($outcome.Seconds)s"
    $enforced += $mine
    if (-not $outcome.TypeChecked) {
        $notAnalyzed += $outcome.Rel
        Write-Host "FAILED: $($outcome.Rel) was not analyzed - it did not type check under the analyzer, so its findings are unknown; see its log in $reports"
    }
}
$lines = @($enforced | ForEach-Object {
    $at = $_.locations[0].physicalLocation
    $file = [uri]::UnescapeDataString(($at.artifactLocation.uri -replace '^file:/+', '')).Replace('\', '/').Replace("$repoRoot/", '')
    "FAILED: $($_.ruleId) ${file}:$($at.region.startLine) - $($_.message.text)"
} | Sort-Object -Unique)
$lines | ForEach-Object { Write-Host $_ }

$scope = "$($targets.Count) of $($judged.Count) project(s), $($excluded.Keys -join ', ') excluded by the operator"
if ($lines.Count -gt 0 -or $notAnalyzed.Count -gt 0) {
    Write-Host "ELEV-GATE: FAILED - $($lines.Count) finding(s), $($notAnalyzed.Count) project(s) not analyzed, over $scope"
    exit 1
}
Write-Host "ELEV-GATE: OK - 0 findings over $scope"
exit 0
