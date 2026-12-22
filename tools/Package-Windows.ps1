#requires -Version 7.0
[CmdletBinding()]
param(
    [string] $OutputPath = (Join-Path $PSScriptRoot '../jtravel3d-win-x64.zip'),
    [switch] $Force
)
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$destination = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutputPath)
if ([IO.Path]::GetExtension($destination) -ne '.zip') { throw 'OutputPath must end with .zip' }
if ((Test-Path -LiteralPath $destination) -and !$Force) { throw "ZIP exists. Use -Force to replace $destination" }

# Publish in a fresh folder, so stale files from dist or another RID cannot leak into the archive.
$tempRoot = [IO.Path]::GetFullPath([IO.Path]::GetTempPath())
$work = Join-Path $tempRoot ("rail3d-" + [Guid]::NewGuid().ToString('N'))
[void][IO.Directory]::CreateDirectory($work)
$staging = Join-Path $work 'package'
$dist = Join-Path $staging 'dist'
$partial = $destination + '.' + [Guid]::NewGuid().ToString('N') + '.partial'
function Copy-RailPackageFile([string] $RelativePath) {
    $file = Get-Item -LiteralPath (Join-Path $root $RelativePath)
    if ($file.PSIsContainer -or $file.Length -eq 0) { throw "Missing content for $RelativePath" }
    $target = Join-Path $staging $RelativePath
    [void][IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($target))
    Copy-Item -LiteralPath $file.FullName -Destination $target
}
try {
    dotnet publish (Join-Path $root 'Rail3D/Rail3D.fsproj') -c Release -r win-x64 --self-contained true -p:OutputType=WinExe -p:DebugType=None -p:DebugSymbols=false --artifacts-path (Join-Path $work 'build') -o $dist
    if ($LASTEXITCODE -ne 0) { throw 'dotnet publish failed' }
    $files = @(
        'README.md','MAP.md','PHOTOS.md','MIGRATION.md','tools/RailTools/README.md','Start-Rail3D.cmd','Get-Maps.ps1',
        'Rail3D/README.md','Rail3D/ENCOUNTER.md','Rail3D/FOURTH-FACULTY.md',
        'dist/licenses/FSharp.Core.txt','dist/licenses/LibTessDotNet.txt',
        'dist/licenses/Raylib-cs.txt','dist/licenses/raylib.txt',
        'assets/FONT-LICENSE.txt','assets/rail.mp3','assets/coast.mp3',
        'maps/board.json','maps/board-geo.json','maps/towns-meta.json','maps/souvenirs.json',
        'maps/font.txt','maps/rounded.ttf','maps/fourth-height.bin','maps/places.bin',
        'maps/routes.bin','maps/links.bin','maps/lines.bin',
        'maps/Chikurei.mesh','maps/Guardian.mesh','maps/fleet.mesh','maps/UnderTsukuba.mesh'
    )
    foreach ($x in 56525,56526) {
        foreach ($z in 26327,26328,26329) { $files += "maps/detail/$x-$z.pbf" }
    }
    foreach ($size in 16,32,48,256) { $files += "assets/chikurei-$size.png" }
    foreach ($index in 0..8) { $files += "assets/bgm$index.mp3" }
    foreach ($index in 0..7) { $files += "maps/diceTick$index.wav" }
    foreach ($cue in 'arrive','coin','depart','duel','fourth','guardian','press','roll','bad','block','card','cash','ending','finish','move','opening','strike','success','tap') {
        $files += "maps/$cue.wav"
    }
    # Explicit sprite list so local screenshots and cached data cannot enter the package.
    $images = @(
        'atlas','islands','cover','japan','blue','red','white','yellow','cards','cloud','coin','cup',
        'daibutsu','dice','express','flag','flower','logo','map','opening','sunset',
        'geo-castle','geo-farm','geo-ferry','geo-fuji','geo-pagoda','geo-sail','geo-torii',
        'geo-tower','geo-whale','ride-air','ride-bus','ride-rail','ride-ship'
    )
    foreach ($index in 0..2) { $images += "face$index","train$index" }
    foreach ($index in 0..8) { $images += "post$index" }
    foreach ($index in 0..31) { $images += "station$index" }
    foreach ($image in $images) { $files += "maps/$image.png" }
    foreach ($path in $files) { Copy-RailPackageFile $path }
    [void][IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($destination))
    [IO.Compression.ZipFile]::CreateFromDirectory($staging, $partial, [IO.Compression.CompressionLevel]::Optimal, $false)
    $check = [IO.Compression.ZipFile]::OpenRead($partial)
    try {
        $names = [Collections.Generic.HashSet[string]]::new([StringComparer]::OrdinalIgnoreCase)
        foreach ($entry in $check.Entries) {
            $name = $entry.FullName.Replace('\','/')
            if ($name.StartsWith('tools/') -and $name -ne 'tools/RailTools/README.md') { throw "Unexpected tool in ZIP: $name" }
            if (!$names.Add($name) -or $name -match '(^|/)(reports|models)/|\.(blend\d*|pmtiles|webp|pdb|woff2|js|cjs|mp4|zip)$') {
                throw "Unexpected ZIP entry $name"
            }
        }
        $required = $files + @('dist/Rail3D.exe','dist/Rail3D.dll','dist/coreclr.dll','dist/raylib.dll')
        foreach ($name in $required) {
            if (!$names.Contains($name)) { throw "Missing ZIP entry $name" }
        }
    } finally { $check.Dispose() }
    [IO.File]::Move($partial, $destination, $Force.IsPresent)
    Get-FileHash -LiteralPath $destination -Algorithm SHA256 | Format-List
} finally {
    if ([IO.File]::Exists($partial)) { Remove-Item -LiteralPath $partial -Force }
    $resolvedWork = (Resolve-Path -LiteralPath $work).Path
    if ([IO.Path]::GetDirectoryName($resolvedWork) -eq $tempRoot.TrimEnd('\','/') -and [IO.Path]::GetFileName($resolvedWork) -match '^rail3d-[0-9a-f]{32}$') {
        Remove-Item -LiteralPath $resolvedWork -Recurse -Force
    }
}