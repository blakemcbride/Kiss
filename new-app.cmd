@echo off
setlocal
REM Create a new application in a directory of its own.  It is the application that comes
REM with Kiss, for you to change into yours, and has Kiss as libs\Kiss.jar.
REM This clone of Kiss is not changed.  Keep it: upgrade-kiss is run from it too.

set FRONTEND=1
set BACKEND=1
if "%~1"=="--no-backend" (
    set BACKEND=
    shift /1
    goto :options
)
if "%~1"=="--no-frontend" (
    set FRONTEND=
    shift /1
)
:options
if "%~1"=="" (
    echo.
    echo Usage: %~nx0 [--no-frontend ^| --no-backend] path-to-new-application
    echo.
    echo --no-frontend makes one with only a back end, such as an MCP or REST server.
    echo --no-backend makes one with only a front end, for the back end of another application.
    echo The directory is created.  It may exist if it is empty except for .git or .svn.
    exit /b 1
)
if not exist src\main\core\org\kissweb\KissTasks.java (
    echo This is to be run in a clone of Kiss.
    exit /b 1
)
set "APP=%~f1"
echo "%APP%\" | findstr /i /l /c:"\"%CD%\\" >nul && (
    echo The application cannot be inside the clone of Kiss.
    exit /b 1
)
REM Hidden files, such as .git, are not listed.
if exist "%APP%" for /f "delims=" %%F in ('dir /b "%APP%"') do (
    echo %APP% exists and is not empty.
    exit /b 1
)

REM The files of a new application.  upgrade-kiss, below, adds those that are part of Kiss.
if not defined BACKEND goto :nobackend
robocopy src\main\backend "%APP%\src\main\backend" /E /XF oauth.db* oauth.ini* >nul
if errorlevel 8 goto :failed
robocopy src\main\precompiled "%APP%\src\main\precompiled" /E >nul
if errorlevel 8 goto :failed
for /f "eol=#" %%F in (app-files\files-backend) do copy /y %%F "%APP%" >nul
:nobackend
if not defined FRONTEND goto :nofrontend
robocopy src\main\frontend "%APP%\src\main\frontend" /E /XD "%CD%\src\main\frontend\kiss" /XF ag-grid-community.min.noStyle.js ckeditor.js >nul
if errorlevel 8 goto :failed
for /f "eol=#" %%F in (app-files\files-frontend) do copy /y %%F "%APP%" >nul
:nofrontend
robocopy AI "%APP%\AI" ApplicationDetails.md >nul
if errorlevel 8 goto :failed
for /f "eol=#" %%F in (app-files\files) do copy /y %%F "%APP%" >nul
if not exist "%APP%\src\main\precompiled" mkdir "%APP%\src\main\precompiled"
if defined BACKEND (
    copy /y app-files\Tasks.java "%APP%\src\main\precompiled\Tasks.java" >nul
) else (
    copy /y app-files\Tasks-frontend.java "%APP%\src\main\precompiled\Tasks.java" >nul
    type app-files\SystemInfo-frontend.js >> "%APP%\src\main\frontend\SystemInfo.js"
)
if defined FRONTEND (
    type app-files\gitignore >> "%APP%\.gitignore"
) else (
    findstr /v /b /c:"/src/main/frontend/" app-files\gitignore >> "%APP%\.gitignore"
)

call upgrade-kiss "%APP%"
if not exist "%APP%\libs\Kiss.jar" goto :failed
pushd "%APP%"
call bld libs
popd
if not exist "%APP%\src\main\.kiss-manifest" goto :failed
REM It builds.  Leave it as it is before it has been built.
pushd "%APP%"
call bld realclean
popd

echo.
echo Your new application is in %APP%
echo.
echo   1. If you develop more than one, give it its own portBase in src\main\precompiled\Tasks.java.
echo   2. In that directory, run: bld develop
if not defined BACKEND (
    echo   3. Go to http://localhost:8100 ^(or your portBase^).  The back end must be running.
    echo      Its address is at the end of src\main\frontend\SystemInfo.js.
) else if defined FRONTEND (
    echo   3. Go to http://localhost:8000 ^(or your portBase^), and log in as kiss with password: password
) else (
    echo   3. The back end is at http://localhost:8001 ^(or your portBase + 1^).
)
exit /b 0

:failed
echo.
echo The application was not completed.  Delete %APP% before trying again.
exit /b 1
