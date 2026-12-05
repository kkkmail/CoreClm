# The ONE source of every version this build is made of, on the Softellect (STL) ring pattern
# (STL: Sys/BuildInfo.ps1, Apps/Vnc/VncBuildInfo.ps1, Apps/Vpn/VpnBuildInfo.ps1, Apps/DistrProc/DpBuildInfo.ps1).
#
#   clmBuildNumber           the CLM family version, <major>.<minor>.<stl-slow-ring-build>.<clm-build>
#   softellectBuildNumber    the STL slow ring every Softellect.* library package is pinned to (Sys, Messaging, Wcf, ...)
#   softellectDpBuildNumber  the STL DP family every Softellect.DistributedProcessing.* package is pinned to
#
# The root Directory.Build.props reads all three out of this file; no project or props file carries a version number.
# PreBuild/IncrementBuildNumber.fsx writes it (together with CoreClm/Primitives/ClmAppVersion.fs): never hand-edit.
# The root Directory.Build.targets fails the build (CLMVERSION) when this file and ClmAppVersion.fs disagree, and
# (CLMSTLRING) when the CLM family or the DP family names a different STL slow ring than the one pinned here.
[string] $global:clmBuildNumber = "8.0.161.1"
[string] $global:softellectBuildNumber = "10.1.404.161"
[string] $global:softellectDpBuildNumber = "1.0.161.1"
