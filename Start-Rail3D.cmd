@echo off
setlocal
cd /d "%~dp0"
if exist "dist\Rail3D.exe" goto :maps
if not exist "Rail3D\Rail3D.fsproj" (
  echo Missing dist\Rail3D.exe. Extract the complete Windows package.
  goto :failed
)
where.exe dotnet.exe >nul 2>&1
if errorlevel 1 goto :buildfailed
echo Building Rail3D for the first launch...
dotnet publish "Rail3D\Rail3D.fsproj" -c Release -p:OutputType=WinExe -o dist
if errorlevel 1 goto :buildfailed
:maps
if exist "maps\japan.pmtiles" goto :play
echo Nationwide GSI map: about 16 GiB. Run again to resume.
echo Optional PLATEAU building heights: about 3 GiB.
choice /C GPN /M "G: GSI only, P: both maps, N: cancel"
if errorlevel 3 exit /b 1
if not errorlevel 1 exit /b 1
set "extra="
if errorlevel 2 set "extra=-WithPlateau"
where pwsh.exe >nul 2>&1
if errorlevel 1 (
  powershell.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0Get-Maps.ps1" %extra%
) else (
  pwsh.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0Get-Maps.ps1" %extra%
)
if errorlevel 1 (
  echo Check Get-Maps.ps1 or see README.md for manual map installation.
  goto :failed
)
:play
start "" "dist\Rail3D.exe"
exit /b 0

:buildfailed
echo Check that the .NET 11 SDK for Windows x64 is installed. See README.md.
:failed
pause
exit /b 1
