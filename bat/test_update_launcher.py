"""Offline launcher checks. Replaces the R invocation in a temporary script.
No pipeline scripts, downloads, speech or notification sounds are executed.
"""
from pathlib import Path
import os,subprocess,tempfile,uuid
ROOT=Path(__file__).resolve().parents[1]
RUNNER=ROOT/'bat/_run_update.ps1'
def main():
    text=RUNNER.read_text(encoding='utf-8')
    native="    & $rscript 'bat/_run_stage.R' $Stage 2>&1 | Tee-Object -FilePath $LogFile -Append"
    assert text.count(native)==1,'Native runner changed: review test isolation before running.'
    mock='''    Add-Content -LiteralPath $env:J_RATINGS_TEST_TRACE -Value $Stage
    if ($Stage -eq $env:J_RATINGS_TEST_FAIL) { $global:LASTEXITCODE=9 } else { $global:LASTEXITCODE=0 }'''
    text=text.replace(native,mock)
    text=text.replace("$logDir = Join-Path $PSScriptRoot 'logs'","$logDir = $env:J_RATINGS_TEST_LOG_DIR")
    text=text.replace('Local\\JRatingsLocalDataUpdate','Local\\JRatingsLauncherTest_'+uuid.uuid4().hex)
    fixture=ROOT/'bat'/('_launcher_fixture_'+uuid.uuid4().hex+'.ps1')
    fixture.write_text(text,encoding='utf-8')
    try:
        with tempfile.TemporaryDirectory(prefix='jratings_launcher_') as temp:
            temp=Path(temp)
            def run(mode,failure=''):
                trace=temp/(uuid.uuid4().hex+'.txt')
                env=dict(os.environ,J_RATINGS_TEST_TRACE=str(trace),J_RATINGS_TEST_FAIL=failure,J_RATINGS_TEST_LOG_DIR=str(temp/'logs'))
                result=subprocess.run(['powershell.exe','-NoProfile','-ExecutionPolicy','Bypass','-File',str(fixture),'-Mode',mode,'-SilentAlerts'],cwd=ROOT,env=env,capture_output=True,text=True,timeout=25)
                stages=trace.read_text(encoding='utf-8-sig').splitlines() if trace.exists() else []
                return result,stages
            success,all_stages=run('all-general')
            assert success.returncode==0,success.stdout+success.stderr
            assert len(all_stages)==23,len(all_stages)
            assert not any('/chess/' in s.lower() for s in all_stages)
            assert 'Completed' in success.stdout and 'Snooker' in success.stdout
            assert 'GORATINGS_SCRAPE_MODE = \'full\'' in text # full remains a separate plan
            for fail in ('scripts/go/05_build_games.R','scripts/EuropeanFootball/01_parse_openfootball.R'):
                result,stages=run('all-general',fail)
                assert result.returncode==1,result.stdout+result.stderr
                assert 'FAILED' in result.stdout
                assert 'scripts/snooker/03_write_json.R' in stages,'Later independent sports must still run'
                if '/go/' in fail:assert 'scripts/go/07_calculate_live_elo.R' not in stages
                else:assert 'scripts/EuropeanFootball/03_write_json.R' not in stages
            single,stages=run('club','scripts/EuropeanFootball/01_parse_openfootball.R')
            assert single.returncode==1 and len(stages)==2,stages
            print('PASS: all 23 stages run in order without Chess; failed sports skip dependent steps; later sports continue; failure exit code/summary preserved; individual launcher still stops on error.')
    finally:fixture.unlink(missing_ok=True)
if __name__=='__main__':main()
