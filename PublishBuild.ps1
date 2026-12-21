param(
    [string]$ReleaseDirectory = (Join-Path $PSScriptRoot 'x64\release-dir'),
    [string]$BuildDirectory = (Join-Path $PSScriptRoot 'x64')
)

$ErrorActionPreference = 'Stop'
$version = (Get-Item (Join-Path $ReleaseDirectory 'LCDSmartie.exe')).VersionInfo.FileVersion
if ($version -notmatch '^\d+\.\d+\.\d+\.\d+$') { throw 'Cannot determine the executable version.' }
$destination = Join-Path $BuildDirectory "LCD Smartie $version"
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
$mirrorSource = Join-Path $ReleaseDirectory 'RemoteDisplay\SmartieRemoteDisplay.exe'
if (-not (Test-Path -LiteralPath $mirrorSource)) { throw "Missing remote display helper: $mirrorSource" }
$mirrorDestination = Join-Path $destination 'RemoteDisplay'
New-Item -ItemType Directory -Force $mirrorDestination | Out-Null
Copy-Item -LiteralPath $mirrorSource -Destination $mirrorDestination -Force
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'Docs\Remote Display Sharing.md') -Destination $mirrorDestination -Force
@"
LCD Smartie $version

Copy the contents of this folder over an existing LCD Smartie installation
with the application closed. Keep PluginBridge and RemoteDisplay intact.

This is an executable update. Existing configuration, display drivers, plugins,
skins and user data remain in the installation.
"@ | Set-Content -LiteralPath (Join-Path $destination 'BUILD.txt') -Encoding UTF8
$directDocs = @('Smartie Direct.md', 'SmartieDirect.ps1', 'SmartieExternal.example.json')
$directDestination = Join-Path $destination 'Direct Control'
foreach ($file in $directDocs) {
    $source = Join-Path (Join-Path $PSScriptRoot 'Docs') $file
    if (Test-Path -LiteralPath $source) {
        New-Item -ItemType Directory -Force $directDestination | Out-Null
        Copy-Item -LiteralPath $source -Destination $directDestination -Force
    }
}
Write-Host "Prepared build $version to $destination"
