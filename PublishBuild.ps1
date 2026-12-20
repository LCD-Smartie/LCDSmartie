param(
    [string]$ReleaseDirectory = (Join-Path $PSScriptRoot 'x64\release-dir'),
    [string]$BuildDirectory = (Join-Path $PSScriptRoot 'x64')
)

$ErrorActionPreference = 'Stop'
$match = [regex]::Match((Get-Content (Join-Path $PSScriptRoot 'UConfig.pas') -Raw), 'Limbo Dev Edition\s+(\d+)')
if (-not $match.Success) { throw 'Cannot determine the Limbo build number.' }
$number = $match.Groups[1].Value
$destination = Join-Path $BuildDirectory "Limbo Dev Edition $number"
$files = @(
    'LCDSmartie.exe',
    'LCDSmartie.exe.config',
    'PluginHost32.exe',
    'PluginHost32.exe.config',
    'PluginHost64.exe',
    'PluginHost64.exe.config',
    'PluginBridge'
)
foreach ($file in $files) {
    $source = Join-Path $ReleaseDirectory $file
    if (-not (Test-Path -LiteralPath $source)) { throw "Missing built file: $source" }
}
New-Item -ItemType Directory -Force $destination | Out-Null
foreach ($file in $files) {
    Copy-Item -LiteralPath (Join-Path $ReleaseDirectory $file) -Destination $destination -Recurse -Force
}
@"
LCD Smartie - Limbo Dev Edition $number

Copy the contents of this folder over an existing LCD Smartie installation
with the application closed. Keep PluginBridge and its subdirectories intact.

This is an executable update. Existing configuration, display drivers, plugins,
skins and user data remain in the installation.
"@ | Set-Content -LiteralPath (Join-Path $destination 'BUILD.txt') -Encoding UTF8
Write-Host "Published build $number to $destination"
