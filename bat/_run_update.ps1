param(
    [Parameter(Mandatory=$true)][string]$Mode,
    [switch]$ValidateOnly,
    [switch]$SilentAlerts
)

$repoRoot = Split-Path -Parent $PSScriptRoot
Set-Location -LiteralPath $repoRoot
$env:J_RATINGS_REPO = $repoRoot
$env:GITHUB_WORKSPACE = $repoRoot
$goStages = @('05_build_games.R','06_build_player_map.R','07_calculate_live_elo.R',
    '08_build_combined_ratings.R','09_build_combined_history.R','02_write_json.R') |
    ForEach-Object { 'scripts/go/' + $_ }
$plans = @{
    'chess-export' = @('scripts/chess/02_write_json.R')
    'chess-update' = @('scripts/chess/01_calculate_elo.R','scripts/chess/02_write_json.R')
    'chess-two-pass' = @('scripts/chess/run_two_pass_rebuild.R')
    'go-quick' = @('scripts/go/run_daily_tournament_results.R')
    'go-weekly' = @('scripts/go/04_scrape_goratings.R') + $goStages + @('scripts/go/build_tournament_links.R')
    'go-full' = @('scripts/go/04_scrape_goratings.R') + $goStages + @('scripts/go/build_tournament_links.R')
    'go-recalculate' = $goStages + @('scripts/go/build_tournament_links.R')
    'club' = @('scripts/EuropeanFootball/00_download_openfootball_current.R',
        'scripts/EuropeanFootball/01_parse_openfootball.R',
        'scripts/EuropeanFootball/02_calculate_elo.R','scripts/EuropeanFootball/03_write_json.R')
    'club-recalculate' = @('scripts/EuropeanFootball/02_calculate_elo.R','scripts/EuropeanFootball/03_write_json.R')
    'international' = @('scripts/world_football/00_download_data.R','scripts/world_football/01_combine_results.R',
        'scripts/world_football/02_calculate_elo.R','scripts/world_football/03_write_json.R')
    'international-recalculate' = @('scripts/world_football/02_calculate_elo.R','scripts/world_football/03_write_json.R')
    'snooker' = @('scripts/snooker/00_refresh_lookups.R','scripts/snooker/01_update_matches.R',
        'scripts/snooker/02_calculate_elo.R','scripts/snooker/03_write_json.R')
    'snooker-recalculate' = @('scripts/snooker/02_calculate_elo.R','scripts/snooker/03_write_json.R')
    'rugby' = @('scripts/world_rugby/00_api_merge.R','scripts/world_rugby/01_calculation.R','scripts/world_rugby/02_write_json.R')
    'rugby-recalculate' = @('scripts/world_rugby/01_calculation.R','scripts/world_rugby/02_write_json.R')
}
$plans['go-top'] = $plans['go-weekly']
$generalModes = @('go-weekly','club','international','rugby','snooker')
$sportNames = @{'go-weekly'='Go'; 'club'='Club Football'; 'international'='International Football';
    'rugby'='Rugby Union'; 'snooker'='Snooker'}
$plans['all-general'] = @($generalModes | ForEach-Object { $plans[$_] })
function Send-UpdateAlert {
    param([string]$Message, [switch]$Failed)
    if ($SilentAlerts) { return }
    try {
        Add-Type -AssemblyName System.Windows.Forms -ErrorAction Stop
        if ($Failed) { [System.Media.SystemSounds]::Hand.Play() }
        else { [System.Media.SystemSounds]::Asterisk.Play() }
    } catch {
        try {
            if ($Failed) { [Console]::Beep(440,350); [Console]::Beep(330,500) }
            else { [Console]::Beep(880,220) }
        } catch { }
    }
    try {
        Add-Type -AssemblyName System.Speech -ErrorAction Stop
        $voice = New-Object System.Speech.Synthesis.SpeechSynthesizer
        try { $voice.Speak($Message) } finally { $voice.Dispose() }
    } catch { } # Lack of an audio device/voice must never abort an update.
}
function Invoke-UpdateStage {
    param([string]$Stage, [string]$LogFile)
    "`nRunning $Stage" | Tee-Object -FilePath $LogFile -Append
    & $rscript 'bat/_run_stage.R' $Stage 2>&1 | Tee-Object -FilePath $LogFile -Append
    if ($LASTEXITCODE -ne 0) { throw "Stage failed: $Stage. See $LogFile. Later stages for this sport were not run." }
}
$exitCode = 1
$mutex = New-Object System.Threading.Mutex($false, 'Local\JRatingsLocalDataUpdate')
$ownsMutex = $false
try {
    if (-not $plans.ContainsKey($Mode)) { throw "Unknown update mode: $Mode" }
    foreach ($stage in $plans[$Mode]) {
        if (-not (Test-Path -LiteralPath $stage)) { throw "Missing script: $stage" }
    }
    $rscript = $env:J_RATINGS_RSCRIPT
    if (-not $rscript) {
        $command = Get-Command Rscript.exe -ErrorAction SilentlyContinue
        if ($command) { $rscript = $command.Source }
    }
    if (-not $rscript) {
        $candidates = Get-ChildItem -Path "$env:ProgramFiles\R\R-*\bin\x64\Rscript.exe", "$env:ProgramFiles\R\R-*\bin\Rscript.exe" -ErrorAction SilentlyContinue |
            Sort-Object FullName -Descending
        if ($candidates) { $rscript = $candidates[0].FullName }
    }
    if (-not $rscript -or -not (Test-Path -LiteralPath $rscript)) {
        throw 'Rscript.exe not found. Set J_RATINGS_RSCRIPT to its full path.'
    }
    if ($ValidateOnly) {
        Write-Output "Validated $Mode using $rscript"
        if ($Mode -eq 'all-general') {
            foreach ($sportMode in $generalModes) {
                Write-Output ("  " + $sportNames[$sportMode] + ': ' + ($plans[$sportMode] -join ', '))
            }
        }
        exit 0
    }
    try { $ownsMutex = $mutex.WaitOne(0) } catch [System.Threading.AbandonedMutexException] { $ownsMutex = $true }
    if (-not $ownsMutex) { throw 'Another BAT update is running. Finish it before starting another.' }
    # These settings apply only to this launcher and its child processes.
    if ($Mode -like 'go-*' -or $Mode -eq 'all-general') {
        Remove-Item Env:GO_DAILY_DATE, Env:GO_DAILY_TOURNAMENT_LINKS, Env:GO_DAILY_FUNCTIONS_ONLY -ErrorAction SilentlyContinue
        $env:GO_TOURNAMENT_LINK_OUTPUT = 'Go/data/tournaments/catalogue'
        if ($Mode -eq 'go-quick') { $env:GO_DAILY_APPLY = 'true' }
        if ($Mode -eq 'go-weekly' -or $Mode -eq 'all-general') { $env:GORATINGS_SCRAPE_MODE = 'weekly' }
        if ($Mode -eq 'go-full') { $env:GORATINGS_SCRAPE_MODE = 'full' }
        if ($Mode -eq 'go-top') {
            $topCount = 0
            $answer = Read-Host 'How many top GoRatings profiles should we check?'
            if (-not [int]::TryParse($answer, [ref]$topCount) -or $topCount -lt 1) {
                throw 'Enter a positive whole number.'
            }
            $env:GORATINGS_SCRAPE_MODE = 'top'
            $env:GORATINGS_TOP_N = "$topCount"
        }
    }
    if ($Mode -eq 'go-full') {
        Write-Host 'Full GoRatings refresh: checks every listed profile and can take a long time.'
        if ((Read-Host 'Type FULL to continue') -cne 'FULL') { throw 'Full refresh cancelled.' }
    }
    $logDir = Join-Path $PSScriptRoot 'logs'
    New-Item -ItemType Directory -Path $logDir -Force | Out-Null
    $logFile = Join-Path $logDir ($Mode + '_' + (Get-Date -Format 'yyyyMMdd_HHmmss') + '.log')
    Write-Host "Mode: $Mode"
    Write-Host "Log: $logFile"
    Write-Host 'Updates local data only. No Git commands, publication or workflow changes.'
    $overallStarted = Get-Date
    if ($Mode -eq 'all-general') {
        Write-Host 'General updates: Go, Club Football, International Football, Rugby Union, Snooker.'
        Write-Host 'Runtime warning: allow more than five minutes, potentially over an hour. Existing request pauses are retained.' -ForegroundColor Yellow
        $results = @()
        for ($sportIndex = 0; $sportIndex -lt $generalModes.Count; $sportIndex++) {
            $sportMode = $generalModes[$sportIndex]
            $sport = $sportNames[$sportMode]
            $started = Get-Date
            "`n=== $sport ($($sportIndex + 1)/$($generalModes.Count)) ===" | Tee-Object -FilePath $logFile -Append
            $succeeded = $false
            $detail = ''
            try {
                foreach ($stage in $plans[$sportMode]) { Invoke-UpdateStage -Stage $stage -LogFile $logFile }
                $succeeded = $true
            } catch {
                $detail = $_.Exception.Message
                "FAILED: $sport. $detail" | Tee-Object -FilePath $logFile -Append
            }
            $minutes = [math]::Round(((Get-Date) - $started).TotalMinutes, 1)
            $status = if ($succeeded) { 'Completed' } else { 'FAILED' }
            $results += [pscustomobject]@{Sport=$sport; Status=$status; Minutes=$minutes; Detail=$detail}
            $next = if ($sportIndex + 1 -lt $generalModes.Count) { $sportNames[$generalModes[$sportIndex + 1]] } else { $null }
            if ($succeeded) {
                $message = "$sport is completed."
                if ($next) { $message += " Moving onto $next." }
                "$message Time: $minutes minutes." | Tee-Object -FilePath $logFile -Append
                Send-UpdateAlert -Message $message
            } else {
                $message = "$sport update failed."
                if ($next) { $message += " Continuing with $next." }
                Send-UpdateAlert -Message $message -Failed
            }
        }
        "`n=== UPDATE SUMMARY ===" | Tee-Object -FilePath $logFile -Append
        ($results | Select-Object Sport, Status, Minutes | Format-Table -AutoSize | Out-String) | Tee-Object -FilePath $logFile -Append
        $failedCount = @($results | Where-Object { $_.Status -eq 'FAILED' }).Count
        $totalMinutes = [math]::Round(((Get-Date) - $overallStarted).TotalMinutes,1)
        "Total time: $totalMinutes minutes. Log: $logFile" | Tee-Object -FilePath $logFile -Append
        if ($failedCount -gt 0) {
            Send-UpdateAlert -Message "Updates finished. $failedCount sports failed. Check the summary." -Failed
            $exitCode = 1
        } else {
            Send-UpdateAlert -Message 'All five sports updates completed.'
            $exitCode = 0
        }
    } else {
        foreach ($stage in $plans[$Mode]) { Invoke-UpdateStage -Stage $stage -LogFile $logFile }
        Write-Host "`nUpdate complete. Log: $logFile" -ForegroundColor Green
        Send-UpdateAlert -Message 'Update completed.'
        $exitCode = 0
    }
} catch {
    Write-Host "`nUPDATE STOPPED: $($_.Exception.Message)" -ForegroundColor Red
    Send-UpdateAlert -Message "Update stopped. Check the console for the error." -Failed
} finally {
    if ($ownsMutex) { $mutex.ReleaseMutex() }
    $mutex.Dispose()
}
exit $exitCode
