[CmdletBinding()]
param(
    [ValidateRange(1,32)][int]$Line = 1,
    [string]$Text,
    [ValidateSet('0','1')][string]$Action,
    [string]$Screens,
    [ValidateRange(0,99)][int]$Theme,
    [switch]$Read
)
$root = 'HKCU:\Software\VB and VBA Program Settings\LCDSmartieDirect'
function Write-Value($section,$name,$value) {
    $key = Join-Path $root $section
    New-Item -Path $key -Force | Out-Null
    New-ItemProperty -Path $key -Name $name -Value ([string]$value) -PropertyType String -Force | Out-Null
}
if ($PSBoundParameters.Count -eq 0) {
    Write-Host 'LCD Smartie External Application Control'
    Write-Host 'Enable External Application Control in LCD Smartie, then click Apply.'
    Write-Host 'Put $(direct1) on an enabled screen and run:'
    Write-Host '  .\SmartieDirect.ps1 -Text "Hello from PowerShell"'
    Write-Host 'Other examples:'
    Write-Host '  .\SmartieDirect.ps1 -Line 2 -Text "Second value"'
    Write-Host '  .\SmartieDirect.ps1 -Action 1'
    Write-Host '  .\SmartieDirect.ps1 -Screens "+5,-7"'
    Write-Host '  .\SmartieDirect.ps1 -Theme 2'
    Write-Host '  .\SmartieDirect.ps1 -Theme 0'
    Write-Host '  .\SmartieDirect.ps1 -Read'
    return
}
try {
    if ($PSBoundParameters.ContainsKey('Text')) { Write-Value 'Lines' ([string]$Line) $Text }
    if ($PSBoundParameters.ContainsKey('Action')) { Write-Value 'Status' 'Command' $Action }
    if ($PSBoundParameters.ContainsKey('Screens')) { Write-Value 'Control' 'Screen' $Screens }
    if ($PSBoundParameters.ContainsKey('Theme')) { Write-Value 'Control' 'Theme' $Theme }
    if ($Read) {
        Get-ItemProperty -LiteralPath (Join-Path $root 'Application') -ErrorAction SilentlyContinue
        Get-ItemProperty -LiteralPath (Join-Path $root 'Feedback') -ErrorAction SilentlyContinue
    } else { Write-Host 'External values written. Use -Read to inspect feedback.' }
} catch { Write-Host "Unable to access the external control registry: $($_.Exception.Message)"; exit 1 }
