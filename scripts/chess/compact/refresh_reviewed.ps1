param([switch]$CheckOnly)
$ErrorActionPreference = 'Stop'
$keyFile = Join-Path $PSScriptRoot '../../../Chess/pipeline_data/compact_trials/chess-seed.dpapi'
$secret = ConvertTo-SecureString (Get-Content -LiteralPath $keyFile -Raw).Trim()
$old = $env:CHESS_SEED_KEY
try {
    $env:CHESS_SEED_KEY = ([pscredential]::new('seed',$secret)).GetNetworkCredential().Password
    $mode = if ($CheckOnly) { 'check' } else { 'refresh' }
    python -B (Join-Path $PSScriptRoot 'refresh_reviewed.py') $mode
    if ($LASTEXITCODE -ne 0) { throw 'Compact checkpoint check failed.' }
} finally {
    $env:CHESS_SEED_KEY = $old
}
