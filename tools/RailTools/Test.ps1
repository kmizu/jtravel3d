#requires -Version 7.0
# Offline reproducibility checks, always generating into a fresh output root.
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path (Join-Path $PSScriptRoot '../..')).Path
$tool = Join-Path $PSScriptRoot 'bin/Release/net11.0/RailTools.dll'
$work = [IO.Directory]::CreateTempSubdirectory('railtools-check-').FullName
function Invoke-RailToolsCheck([string] $Command, [string[]] $Options = @()) {
    dotnet $tool $Command --root $root --out $work @Options
    if ($LASTEXITCODE -ne 0) { throw "$Command failed" }
}
try {
    dotnet build (Join-Path $PSScriptRoot 'RailTools.fsproj') -c Release
    if ($LASTEXITCODE -ne 0) { throw 'Build failed' }
    Invoke-RailToolsCheck board-check
    Invoke-RailToolsCheck icons
    $ico = [IO.File]::ReadAllBytes((Join-Path $work 'favicon.ico'))
    $sizes = @(16,20,24,32,40,48,64,128,256)
    if ([BitConverter]::ToUInt16($ico,4) -ne $sizes.Count) { throw 'Missing ICO entries' }
    foreach ($i in 0..($sizes.Count - 1)) {
        $p = 6 + 16 * $i
        $offset = [BitConverter]::ToInt32($ico, $p + 12)
        $length = [BitConverter]::ToInt32($ico, $p + 8)
        $expected = $sizes[$i]
        if ($ico[$p] -ne ($expected % 256) -or $offset + $length -gt $ico.Length -or
            [BitConverter]::ToUInt32($ico,$offset) -ne 0x474e5089 -or
            [Net.IPAddress]::NetworkToHostOrder([BitConverter]::ToInt32($ico,$offset+16)) -ne $expected -or
            [Net.IPAddress]::NetworkToHostOrder([BitConverter]::ToInt32($ico,$offset+20)) -ne $expected) {
            throw "Bad icon at size $expected"
        }
    }
    Invoke-RailToolsCheck fourth-height
    Invoke-RailToolsCheck sounds
    $generated = @(Get-ChildItem -LiteralPath (Join-Path $work 'maps') -Filter '*.wav')
    if ($generated.Count -ne 19) { throw 'Expected 19 audio clips' }
    $generated += Get-Item -LiteralPath (Join-Path $work 'maps/fourth-height.bin')
    foreach ($file in $generated) {
        $reference = Join-Path $root ('maps/' + $file.Name)
        if ((Get-FileHash -LiteralPath $reference).Hash -ne (Get-FileHash -LiteralPath $file.FullName).Hash) {
            throw "Generated content differs for $($file.Name)"
        }
    }
    if (Test-Path (Join-Path $root 'maps/*.blend')) {
        Invoke-RailToolsCheck model-sanitize @('--dry-run')
        if (Test-Path -LiteralPath (Join-Path $work 'models')) { throw 'Model dry run wrote files' }
    } else { Write-Host 'Skipping model check because local Blender sources are absent.' }
    Write-Host 'PASS RailTools'
} finally {
    $path = (Resolve-Path -LiteralPath $work).Path
    if ([IO.Path]::GetDirectoryName($path) -eq [IO.Path]::GetTempPath().TrimEnd('\','/') -and
        [IO.Path]::GetFileName($path).StartsWith('railtools-check-')) {
        Remove-Item -LiteralPath $path -Recurse -Force
    }
}
