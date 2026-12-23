@echo off
rem Signs one release per solver and uploads it to the DP distributors. Replaces PartitionerAdm's sendallsolvers, which
rem STL dropped (its spec 0225). The version is CLM's own, so bump CLM and rebuild before releasing changed solvers.
rem Each release prints its hash. Put it in a policy file, for example
rem   { "release": "<hash>", "groups": [ { "subscribers": [ "<first worker>" ] }, { "subscribers": [ "<the others>" ] } ] }
rem and roll it out, one policy file per solver:
rem   DpAdm.exe rollout solver-poisson <policy file>
rem   DpAdm.exe status solver-poisson
setlocal
set "DPADM=C:\GitHub\Softellect\Apps\DistrProc\DpAdm\bin\x64\Release\net10.0\DpAdm.exe"
set "CLM=C:\GitHub\CoreClm\CoreClm"
set "BUNDLES=C:\GitHub\CoreClm\.artifacts\solvers"

set "VERSION="
for /f "tokens=2 delims==" %%a in ('findstr /c:"$global:clmBuildNumber" "%CLM%\ClmBuildInfo.ps1"') do for %%b in (%%a) do set "VERSION=%%~b"
if not defined VERSION echo Cannot read the CLM version from %CLM%\ClmBuildInfo.ps1& exit /b 1

if not exist "%BUNDLES%" mkdir "%BUNDLES%"
call :release solver-poisson PoissonSolverRunner || exit /b 1
call :release solver-poisson2 PoissonSolverRunner2 || exit /b 1
exit /b 0

:release
"%DPADM%" release "%BUNDLES%\%1-%VERSION%.bundle" --payload "%CLM%\%2\bin\x64\Release\net10.0" --app %1 --platform windows --version %VERSION% --compatibility 1 --floor 1
exit /b %ERRORLEVEL%
