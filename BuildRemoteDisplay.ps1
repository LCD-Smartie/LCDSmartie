param([string]$RuntimeVersion = '10.0.16')
$ErrorActionPreference = 'Stop'
[xml]$project = Get-Content (Join-Path $PSScriptRoot 'LCDSmartie.lpi') -Raw
$version = $project.CONFIG.ProjectOptions.VersionInfo.StringTable.ProductVersion
$output = Join-Path $PSScriptRoot 'x64\release-dir\RemoteDisplay'
dotnet publish (Join-Path $PSScriptRoot 'RemoteDisplayHost\SmartieRemoteDisplay.csproj') -c Release -r win-x64 --self-contained true -p:PublishSingleFile=true -p:IncludeNativeLibrariesForSelfExtract=true -p:DebugType=None -p:DebugSymbols=false "-p:Version=$version" "-p:RuntimeFrameworkVersion=$RuntimeVersion" -o $output
if ($LASTEXITCODE -ne 0) { throw 'Remote display helper build failed.' }
