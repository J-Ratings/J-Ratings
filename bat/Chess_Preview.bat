@echo off
setlocal
cd /d "%~dp0.."
if not exist "Chess\data\classical\players.json" (
  echo Chess website data has not been exported. Run Chess_Website_Preview.bat first.
  pause
  exit /b 1
)
python scripts/chess/preview_site.py
pause
