@echo off
setlocal
pushd "%~dp0"

if not "%OS%"=="Windows_NT" (
    if "%~1"=="" (
        wmake all install
    ) else (
        wmake %*
    )
    set "ERR=%ERRORLEVEL%"
    popd
    exit /b %ERR%
)

if /i "%~1"=="clean" (
    for %%f in (*.obj *.err *.map *.o zrdx0.exe zrdx.exe zrdxu.exe zrdxpe.exe zrdxrdf.exe zrdxpe0.exe zrdxpu.exe zrdxpm0.exe zrdxpmu.exe zrdxrdf0.exe zrdxru.exe aligner.exe align32w.exe zconf.exe zconf32w.exe zrdxdpmi.exe binder\zbind.exe binder\zbind32w.exe binder\stub-le.exe binder\stub-pe.exe binder\stub-pmx.exe binder\stub-rdf.exe) do (
        if exist "%%f" del /q "%%f"
    )
    popd
    exit /b 0
)

python "%~dp0mkwin.py" %*
set "ERR=%ERRORLEVEL%"
popd
if not "%ERR%"=="0" exit /b 1
exit /b 0
