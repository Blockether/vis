# Install Vis on Windows: download the vis-agent binary of the newest release,
# check it against the SHA256SUMS of that release, then run `vis-agent install`
# with the arguments of this script.
#
#   irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
#   & ([scriptblock]::Create((irm .../install.ps1))) --track beta
#
# VIS_AGENT_TAG selects a release (vX.Y.Z or beta-<commit>) for this binary.
# VIS_REPO_SLUG selects another GitHub repository. VIS_AGENT_RELEASES uses a
# local release folder (<dir>\<tag>\<asset>, <dir>\latest) for tests.
$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'

switch ([System.Runtime.InteropServices.RuntimeInformation]::OSArchitecture) {
    # The native arm64 bundle has no runtime package yet. Windows on ARM64 runs the
    # x64 build through its x64 emulation until the runtime pin has windows-arm64.
    'X64' { $target = 'x86_64-pc-windows-msvc' }
    'Arm64' { $target = 'x86_64-pc-windows-msvc' }
    default { throw "install.ps1: no Vis release for Windows $_" }
}
$asset = "vis-agent-$target.exe"
$slug = if ($env:VIS_REPO_SLUG) { $env:VIS_REPO_SLUG } else { 'Blockether/vis' }
$tag = $env:VIS_AGENT_TAG

$tmp = Join-Path ([System.IO.Path]::GetTempPath()) ("vis-install-" + [System.Guid]::NewGuid())
New-Item -ItemType Directory -Path $tmp | Out-Null

function Get-ReleaseFile([string]$Name, [string]$File) {
    if ($env:VIS_AGENT_RELEASES) {
        if (-not $script:tag) {
            $script:tag = (Get-Content -Raw (Join-Path $env:VIS_AGENT_RELEASES 'latest')).Trim()
        }
        Copy-Item (Join-Path (Join-Path $env:VIS_AGENT_RELEASES $script:tag) $Name) $File
    } else {
        $url = if ($script:tag) {
            "https://github.com/$slug/releases/download/$($script:tag)/$Name"
        } else {
            "https://github.com/$slug/releases/latest/download/$Name"
        }
        Invoke-WebRequest -UseBasicParsing -Uri $url -OutFile $File
    }
}

try {
    $sums = Join-Path $tmp 'SHA256SUMS'
    $exe = Join-Path $tmp 'vis-agent.exe'
    Get-ReleaseFile 'SHA256SUMS' $sums
    Get-ReleaseFile $asset $exe
    $want = $null
    foreach ($line in Get-Content $sums) {
        $parts = $line -split '\s+', 2
        if ($parts.Count -eq 2 -and $parts[1].TrimStart('*') -eq $asset) { $want = $parts[0].ToLowerInvariant() }
    }
    if (-not $want) { throw "install.ps1: SHA256SUMS has no line for $asset" }
    # Get-FileHash is missing when Windows PowerShell inherits the module path of PowerShell 7.
    $sha = [System.Security.Cryptography.SHA256]::Create()
    $stream = [System.IO.File]::OpenRead($exe)
    try { $got = (-join ($sha.ComputeHash($stream) | ForEach-Object { $_.ToString('x2') })) } finally { $stream.Dispose(); $sha.Dispose() }
    if ($got -ne $want) { throw "install.ps1: checksum mismatch for ${asset}: expected $want, got $got" }
    & $exe install @args
    if ($LASTEXITCODE -ne 0) { throw "install.ps1: vis-agent install failed ($LASTEXITCODE)" }
} finally {
    Remove-Item -Recurse -Force $tmp -ErrorAction SilentlyContinue
}
