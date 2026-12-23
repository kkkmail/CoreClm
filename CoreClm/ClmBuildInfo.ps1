# The ONE source of every version this build is made of, on the Softellect (STL) ring pattern (STL: Sys/BuildInfo.ps1).
#
#   clmBuildNumber           CLM's own version, <FSharp.Core version>.<clm-build>, as STL's slow ring
#   softellectBuildNumber    the STL slow ring every Softellect.* library package is pinned to (Sys, Messaging, Wcf, ...)
#   softellectDpBuildNumber  the STL DP family every Softellect.DistributedProcessing.* package is pinned to
#
# The root Directory.Build.props reads all three out of this file; no project or props file carries a version number.
# PreBuild/IncrementBuildNumber.fsx writes it (together with CoreClm/Primitives/ClmAppVersion.fs): never hand-edit.
# The root Directory.Build.targets fails the build (CLMVERSION) when this file and ClmAppVersion.fs disagree or the
# version does not start with the FSharp.Core version, and (CLMSTLRING) when the DP family names a different STL slow
# ring than the one pinned here.
[string] $global:clmBuildNumber = "10.1.405.3"
[string] $global:softellectBuildNumber = "10.1.405.171"
[string] $global:softellectDpBuildNumber = "1.0.171.2"
