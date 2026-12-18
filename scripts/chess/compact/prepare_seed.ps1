param([switch]$CopyKey)
$ErrorActionPreference = 'Stop'
if (-not $IsWindows -and $env:OS -ne 'Windows_NT') { throw "Run on Windows." }
$private = Join-Path $PSScriptRoot '../../../Chess/pipeline_data/compact_trials'
$keyFile = Join-Path $private 'chess-seed.dpapi'
$bundle = Join-Path $PSScriptRoot 'chess-seed.enc'
if (-not (Test-Path -LiteralPath $keyFile)) {
    if ($CopyKey -or (Test-Path -LiteralPath $bundle)) { throw 'Existing seed key unavailable.' }
    $bytes = New-Object byte[] 32
    $rng = [Security.Cryptography.RandomNumberGenerator]::Create()
    try { $rng.GetBytes($bytes) } finally { $rng.Dispose() }
    $secret = ConvertTo-SecureString ([Convert]::ToBase64String($bytes)) -AsPlainText -Force
    ConvertFrom-SecureString $secret | Set-Content -LiteralPath $keyFile -Encoding ascii
}
$secret = ConvertTo-SecureString (Get-Content -LiteralPath $keyFile -Raw).Trim()
$credential = [pscredential]::new('seed',$secret)
if ($CopyKey) {
    Set-Clipboard -Value $credential.GetNetworkCredential().Password
    Write-Output 'Paste into the CHESS_SEED_KEY secret, then clear your clipboard.'
} else {
    $old = $env:CHESS_SEED_KEY
    try {
        $env:CHESS_SEED_KEY = $credential.GetNetworkCredential().Password
        python -B (Join-Path $PSScriptRoot 'bundle.py') pack
        if ($LASTEXITCODE -ne 0) { throw 'Packaging failed.' }
    } finally { $env:CHESS_SEED_KEY = $old }
}
