@echo off
setlocal
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0_run_update.ps1" -Mode chess-export
if errorlevel 1 (
  echo Website export failed. See the log above.
  pause
  exit /b 1
)
cd /d "%~dp0.."
python scripts/chess/preview_site.py
pause
