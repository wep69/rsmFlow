@echo off
setlocal
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0VALIDAR_WINDOWS11.ps1" %*
set "RESULT=%ERRORLEVEL%"
echo.
echo Diagnostic exit code: %RESULT%. Read gates.csv and reports.zip.
echo No release promotion performed.
pause
exit /b %RESULT%
