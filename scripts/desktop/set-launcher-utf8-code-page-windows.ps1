param([string]$Exe)

$ErrorActionPreference = 'Stop'

$mt = Get-ChildItem "${env:ProgramFiles(x86)}\Windows Kits\10\bin" -Recurse -Filter mt.exe |
  Where-Object { $_.FullName -match '\\x64\\' } | Sort-Object FullName | Select-Object -Last 1
if (-not $mt) { throw 'mt.exe from the Windows SDK is required' }

$manifest = Join-Path ([IO.Path]::GetTempPath()) 'simplex-launcher.manifest'
& $mt.FullName -nologo "-inputresource:$Exe;#1" "-out:$manifest"
if ($LASTEXITCODE -ne 0) { throw "mt.exe could not read the manifest of $Exe" }

[xml]$doc = Get-Content $manifest
$asmV3 = 'urn:schemas-microsoft-com:asm.v3'
$application = $doc.assembly.GetElementsByTagName('application', $asmV3) | Select-Object -First 1
if (-not $application) { $application = $doc.assembly.AppendChild($doc.CreateElement('application', $asmV3)) }
$settings = $application.GetElementsByTagName('windowsSettings', $asmV3) | Select-Object -First 1
if (-not $settings) { $settings = $application.AppendChild($doc.CreateElement('windowsSettings', $asmV3)) }
$codePage = $doc.CreateElement('activeCodePage', 'http://schemas.microsoft.com/SMI/2019/WindowsSettings')
$codePage.InnerText = 'UTF-8'
$settings.AppendChild($codePage) | Out-Null
$doc.Save($manifest)

$file = Get-Item -LiteralPath $Exe
$readOnly = $file.IsReadOnly
Write-Host "$Exe read-only: $readOnly"
$file.IsReadOnly = $false
for ($attempt = 1; $attempt -le 5; $attempt++) {
  & $mt.FullName -nologo -manifest $manifest "-outputresource:$Exe;#1"
  if ($LASTEXITCODE -eq 0) { break }
  Start-Sleep -Seconds 3
}
if ($LASTEXITCODE -ne 0) { throw "mt.exe could not write the manifest of $Exe" }
$file.IsReadOnly = $readOnly
Remove-Item $manifest
