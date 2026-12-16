#requires -Version 7.3
# Build the Windows package and test it with the selected Python.
[CmdletBinding()]
param([string]$Python = 'python')

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
if (-not $IsWindows) { throw 'Windows package tests require Windows.' }
$repo = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$architecture = [System.Runtime.InteropServices.RuntimeInformation]::OSArchitecture
$target = switch ($architecture) {
    'X64' { 'windows-x64' }
    'Arm64' { 'windows-arm64' }
    default { throw "Unsupported Windows architecture: $architecture" }
}
$saved = [System.Environment]::GetEnvironmentVariable('VIS_PYTHON_SESSION_PACKAGE')
$package = Join-Path ([System.IO.Path]::GetTempPath()) "vis-python-package-$([guid]::NewGuid())"
Push-Location $repo
try {
    & $Python -I -B build-package.py $target $package
    $env:VIS_PYTHON_SESSION_PACKAGE = $package
    & $Python -m pytest test/package_prepare_test.py
}
finally {
    $env:VIS_PYTHON_SESSION_PACKAGE = $saved
    if (Test-Path -LiteralPath $package) { Remove-Item -LiteralPath $package -Recurse -Force }
    Pop-Location
}
