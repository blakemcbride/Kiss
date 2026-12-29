@echo off
setlocal
REM Upgrade a Kiss-based application to the version of Kiss in this directory.
REM The next bld in the application does the rest.

if "%~1"=="" (
    echo.
    echo This is to be run from the Kiss clone and not your application project directory.
    echo.
    echo Usage: %~nx0 path-to-kiss-based-application
    echo.
    echo Commit or back up your application before running this.
    exit /b 1
)
if not exist src\main\core\org\kissweb\KissTasks.java (
    echo This is not a Kiss clone.
    exit /b 1
)
if not exist "%~1\src\main\precompiled\Tasks.java" (
    echo %~1 is not a Kiss-based application.
    exit /b 1
)
if exist "%~1\src\main\core\" (
    echo %~1 has its own copy of the Kiss source.  It must be converted first; see the manual.
    exit /b 1
)

if exist work\Kiss.jar del /f /q work\Kiss.jar
if exist work\Kiss-sources.jar del /f /q work\Kiss-sources.jar
call bld jar
if not exist work\Kiss-sources.jar (
    echo Kiss.jar could not be built.  Nothing was changed.
    exit /b 1
)

REM These jars are part of Kiss.  Two versions of one must not be there together.
if not exist "%~1\libs" mkdir "%~1\libs"
for %%N in (commons-compress commons-io commons-lang3) do (
    if exist "%~1\libs\%%N-*.jar" del /f /q "%~1\libs\%%N-*.jar"
    copy /y libs\%%N-*.jar "%~1\libs" >nul
)
if exist "%~1\src\main\backend\" copy /y libs\abcl.jar "%~1\libs" >nul
copy /y work\Kiss.jar "%~1\libs" >nul
for %%F in (bld bld.cmd build.xml SimpleWebServer.jar) do copy /y %%F "%~1" >nul

echo.
echo See Changes.txt for what is new.  Run bld in the application to finish.
