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
    call :wipe *.obj *.err *.map *.o zrdx0.exe zrdx.exe zrdxu.exe
    call :wipe zrdxpe.exe zrdxrdf.exe zrdxpe0.exe zrdxpu.exe
    call :wipe zrdxpm0.exe zrdxpmu.exe zrdxrdf0.exe zrdxru.exe
    call :wipe aligner.exe alignp.exe zconf.exe zconfp.exe
    call :wipe zbind0.exe zconf0.exe align0.exe kernel32.dl
    call :wipe msvcrt.dl zrdxdpmi.exe binder\zbind.exe
    call :wipe binder\zbindp.exe binder\stub-le.exe
    call :wipe binder\stub-pe.exe binder\stub-pmx.exe
    call :wipe binder\stub-rdf.exe
    popd
    exit /b 0
)

python "%~dp0mkwin.py" %*
set "ERR=%ERRORLEVEL%"
popd
if not "%ERR%"=="0" exit /b 1
exit /b 0

:wipe
for %%f in (%*) do if exist "%%f" del /q "%%f"
exit /b 0
