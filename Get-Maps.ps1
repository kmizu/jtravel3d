# The GSI base map is required. Use -WithPlateau for measured heights.
param([switch]$WithPlateau)
$ErrorActionPreference = 'Stop'
$destination = Join-Path $PSScriptRoot 'maps'
New-Item -ItemType Directory -Force -Path $destination | Out-Null
function Test-RailMap([string]$Path) {
    $reader = [IO.File]::OpenRead($Path)
    try {
        $header = New-Object byte[] 127
        if ($reader.Read($header,0,127) -ne 127) {return $false}
        $extent = [BitConverter]::ToUInt64($header,56) + [BitConverter]::ToUInt64($header,64)
        return ([Text.Encoding]::ASCII.GetString($header,0,7) -eq 'PMTiles' -and $header[7] -eq 3 -and $extent -gt 127 -and $extent -eq $reader.Length)
    } finally { $reader.Dispose() }
}
function Get-RailMap([string]$FileName,[string]$Address) {
    $path = Join-Path $destination $FileName
    if (Test-Path -LiteralPath $path) {
        if (!(Test-RailMap $path)) {throw "Unexpected existing archive. Check $path before retrying."}
    } else {
        $part = "$path.partial"
        if (!(Test-Path -LiteralPath $part) -or !(Test-RailMap $part)) {
            Write-Host "Downloading $FileName. If interrupted, run this script again to resume."
            & curl.exe --fail --location --proto '=https' --retry 4 --continue-at - --output $part $Address
            if ($LASTEXITCODE -ne 0) {throw "curl failed with exit code $LASTEXITCODE"}
            if (!(Test-RailMap $part)) {throw "Unexpected archive length or format in $part"}
        }
        Move-Item -LiteralPath $part -Destination $path
    }
    Write-Host "Ready: $FileName"
}
Get-RailMap 'japan.pmtiles' 'https://cyberjapandata.gsi.go.jp/xyz/optimal_bvmap-v1/optimal_bvmap-v1.pmtiles'
if ($WithPlateau) { Get-RailMap 'PLATEAU_2023_LOD0.pmtiles' 'https://shiworks.xsrv.jp/pmtiles-data/plateau/PLATEAU_2023_LOD0.pmtiles' }

