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
    for %%f in (*.obj *.err *.map *.o zrdx0.exe zrdx.exe zrdxu.exe zrdxpe.exe zrdxrdf.exe zrdxpe0.exe zrdxpu.exe zrdxpm0.exe zrdxpmu.exe zrdxrdf0.exe zrdxru.exe aligner.exe alignp.exe zconf.exe zconfp.exe zbind0.exe zconf0.exe align0.exe kernel32.dl msvcrt.dl zrdxdpmi.exe binder\zbind.exe binder\zbindp.exe binder\stub-le.exe binder\stub-pe.exe binder\stub-pmx.exe binder\stub-rdf.exe) do (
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
