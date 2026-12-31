# Install Vis on Windows: download the archive of the newest release, check it
# against the SHA256SUMS of that release, unpack vis-agent, then run `vis-agent
# install` with the arguments of this script. `vis-agent install` also installs the
# PowerShell completion and loads it from your PowerShell profiles.
# --no-modify-path keeps the profiles unchanged.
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
    'X64' { $target = 'x86_64-pc-windows-msvc' }
    'Arm64' { $target = 'aarch64-pc-windows-msvc' }
    default { throw "install.ps1: no Vis release for Windows $_" }
}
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
    # One release archive holds the program and all that it installs.
    $asset = $null
    foreach ($line in Get-Content $sums) {
        if ($line -match "^([0-9A-Fa-f]{64})\s+\*?(vis-[0-9][0-9A-Za-z.-]*-$target\.zip)\s*$") {
            $want = $Matches[1].ToLowerInvariant()
            $asset = $Matches[2]
        }
    }
    if (-not $asset) { throw "install.ps1: SHA256SUMS has no archive for $target" }
    $archive = Join-Path $tmp $asset
    Get-ReleaseFile $asset $archive
    # Get-FileHash is missing when Windows PowerShell inherits the module path of PowerShell 7.
    $sha = [System.Security.Cryptography.SHA256]::Create()
    $stream = [System.IO.File]::OpenRead($archive)
    try { $got = (-join ($sha.ComputeHash($stream) | ForEach-Object { $_.ToString('x2') })) } finally { $stream.Dispose(); $sha.Dispose() }
    if ($got -ne $want) { throw "install.ps1: checksum mismatch for ${asset}: expected $want, got $got" }
    Add-Type -AssemblyName System.IO.Compression.FileSystem
    $zip = [System.IO.Compression.ZipFile]::OpenRead($archive)
    try { [System.IO.Compression.ZipFileExtensions]::ExtractToFile($zip.GetEntry('vis-agent-native.exe'), $exe) } finally { $zip.Dispose() }
    $env:VIS_AGENT_ARCHIVE = $archive
    & $exe install @args
    if ($LASTEXITCODE -ne 0) { throw "install.ps1: vis-agent install failed ($LASTEXITCODE)" }
} finally {
    Remove-Item Env:VIS_AGENT_ARCHIVE -ErrorAction SilentlyContinue
    Remove-Item -Recurse -Force $tmp -ErrorAction SilentlyContinue
}
