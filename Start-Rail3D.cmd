@echo off
setlocal
cd /d "%~dp0"
if not exist "dist\Rail3D.exe" (
  echo Build the game first or download the Windows ZIP from GitHub Releases.
  goto :failed
)
if exist "maps\japan.pmtiles" if exist "maps\PLATEAU_2023_LOD0.pmtiles" goto :play
echo First run: download two nationwide maps from GSI and shiworks.
echo Requires about 21 GB of free space. Run again to resume.
choice /C YN /M "Download now"
if errorlevel 2 exit /b 1
call :get japan.pmtiles https://cyberjapandata.gsi.go.jp/xyz/optimal_bvmap-v1/optimal_bvmap-v1.pmtiles 16900460966
if errorlevel 1 goto :failed
call :get PLATEAU_2023_LOD0.pmtiles https://shiworks.xsrv.jp/pmtiles-data/plateau/PLATEAU_2023_LOD0.pmtiles 3134912302
if errorlevel 1 goto :failed
:play
start "" "dist\Rail3D.exe"
exit /b 0

:get
if exist "maps\%~1" exit /b 0
curl.exe --fail --location --proto "=https" --retry 4 --continue-at - --output "maps\%~1.partial" "%~2"
if errorlevel 1 exit /b 1
for %%G in ("maps\%~1.partial") do if not "%%~zG"=="%~3" (
  echo Archive size differs from the tested version. See Get-Maps.ps1 and MAP.md.
  exit /b 1
)
ren "maps\%~1.partial" "%~1"
exit /b %errorlevel%

:failed
echo Could not start the game. See README.md.
pause
exit /b 1
