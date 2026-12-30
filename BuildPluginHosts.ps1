param(
    [string]$OutputDirectory = (Join-Path $PSScriptRoot 'x64\release-dir'),
    [string]$VisualStudioDirectory
)

$ErrorActionPreference = 'Stop'
$root = $PSScriptRoot
[xml]$project = Get-Content (Join-Path $root 'LCDSmartie.lpi') -Raw
$productVersion = [version]$project.CONFIG.ProjectOptions.VersionInfo.StringTable.ProductVersion
$buildNumber = $productVersion.Revision
$productResourceVersion = $productVersion.ToString().Replace('.', ',')
$componentVersion = "2.0.0.$buildNumber"
function Write-VersionResource($Path, $Description, $OriginalFilename, $FileType) {
    @"
#include <windows.h>
VS_VERSION_INFO VERSIONINFO
 FILEVERSION 2,0,0,$buildNumber
 PRODUCTVERSION $productResourceVersion
 FILEFLAGSMASK VS_FFI_FILEFLAGSMASK
 FILEFLAGS 0
 FILEOS VOS_NT_WINDOWS32
 FILETYPE $FileType
 FILESUBTYPE 0
BEGIN
 BLOCK "StringFileInfo"
 BEGIN
  BLOCK "040904B0"
  BEGIN
   VALUE "CompanyName", "LCD Smartie team\0"
   VALUE "FileDescription", "$Description\0"
   VALUE "FileVersion", "$componentVersion\0"
   VALUE "OriginalFilename", "$OriginalFilename\0"
   VALUE "ProductName", "LCD Smartie\0"
   VALUE "ProductVersion", "$productVersion\0"
  END
 END
 BLOCK "VarFileInfo"
 BEGIN
  VALUE "Translation", 0x0409, 1200
 END
END
"@ | Set-Content -LiteralPath $Path -Encoding ASCII
}
if (-not $VisualStudioDirectory) {
    $vswhere = Join-Path ${env:ProgramFiles(x86)} 'Microsoft Visual Studio\Installer\vswhere.exe'
    $VisualStudioDirectory = & $vswhere -latest -products '*' -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath
}
if (-not $VisualStudioDirectory) {
    throw 'Visual Studio with x86/x64 C++ and C++/CLI build tools is required.'
}
$devCmd = Join-Path $VisualStudioDirectory 'Common7\Tools\VsDevCmd.bat'
$redist = Get-ChildItem (Join-Path $VisualStudioDirectory 'VC\Redist\MSVC') -Directory |
    Where-Object Name -Match '^\d+\.\d+\.\d+$' |
    Sort-Object { [version]$_.Name } -Descending | Select-Object -First 1
if (-not $redist) { throw 'MSVC redistributable files were not found.' }

$stage = Join-Path $env:TEMP ('LCDSmartie plugin build ' + [Guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Force $stage | Out-Null
foreach ($arch in @('x64', 'x86')) {
    $hostName = if ($arch -eq 'x64') { 'PluginHost64.exe' } else { 'PluginHost32.exe' }
    $archStage = Join-Path $stage $arch
    New-Item -ItemType Directory -Force $archStage | Out-Null
    Write-VersionResource (Join-Path $archStage 'host.rc') "LCD Smartie isolated plugin host ($arch)" $hostName 'VFT_APP'
    Write-VersionResource (Join-Path $archStage 'bridge.rc') "LCD Smartie managed plugin bridge ($arch)" 'DNBridge.dll' 'VFT_DLL'
    $batch = Join-Path $archStage 'compile.cmd'
    @"
@echo off
call "$devCmd" -arch=$arch -host_arch=x64
if errorlevel 1 exit /b 1
cd /d "$archStage"
rc /nologo /fo host.res host.rc
if errorlevel 1 exit /b 1
rc /nologo /fo bridge.res bridge.rc
if errorlevel 1 exit /b 1
cl /nologo /std:c++17 /EHsc /O2 /MT /DUNICODE /D_UNICODE "$root\LegacyLoader\PluginHost.cpp" host.res /Fe:"$hostName" /link user32.lib
if errorlevel 1 exit /b 1
cl /nologo /clr /LD /MD /EHa /O2 "$root\DNBridge\DNBridge.cpp" bridge.res /Fe:"DNBridge.dll"
exit /b %errorlevel%
"@ | Set-Content -LiteralPath $batch -Encoding ASCII
    & $batch
    if ($LASTEXITCODE -ne 0) { throw "Plugin host build failed for $arch (stage: $stage)." }
    $crt = Get-ChildItem (Join-Path $redist.FullName $arch) -Directory |
        Where-Object Name -Match '^Microsoft\.VC\d+\.CRT$' | Select-Object -First 1
    if (-not $crt) { throw "MSVC redistributable files not found for $arch." }
    Copy-Item (Join-Path $crt.FullName '*.dll') $archStage
}

# Publish only after both architectures compiled successfully.
New-Item -ItemType Directory -Force $OutputDirectory | Out-Null
foreach ($arch in @('x64', 'x86')) {
    $hostName = if ($arch -eq 'x64') { 'PluginHost64.exe' } else { 'PluginHost32.exe' }
    $archStage = Join-Path $stage $arch
    $bridgeDirectory = Join-Path $OutputDirectory "PluginBridge\$arch"
    New-Item -ItemType Directory -Force $bridgeDirectory | Out-Null
    Copy-Item (Join-Path $archStage $hostName) (Join-Path $OutputDirectory $hostName) -Force
    Copy-Item (Join-Path $root 'release-dir\LCDSmartie.exe.config') (Join-Path $OutputDirectory "$hostName.config") -Force
    Copy-Item (Join-Path $archStage '*.dll') $bridgeDirectory -Force
}
$dotnet = Join-Path $env:ProgramFiles 'dotnet\dotnet.exe'
if (-not (Test-Path -LiteralPath $dotnet)) { throw '.NET 10 SDK is required to build the modern plugin workers.' }
foreach ($arch in @('x64', 'x86')) {
    $modernDirectory = Join-Path $OutputDirectory "PluginBridge\$arch\Modern"
    & $dotnet publish (Join-Path $root 'ModernPluginHost\PluginHostModern.csproj') -c Release -r "win-$arch" --self-contained false -p:Version=$componentVersion -o $modernDirectory
    if ($LASTEXITCODE -ne 0) { throw "Modern .NET plugin host build failed for $arch." }
}
Write-Host "Plugin hosts and architecture-specific managed bridge files built into $OutputDirectory"
