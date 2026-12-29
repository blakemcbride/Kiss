@echo off
setlocal
REM Create a new application in a directory of its own.  It is the application that comes
REM with Kiss, for you to change into yours, and has Kiss as libs\Kiss.jar.
REM This clone of Kiss is not changed.  Keep it: upgrade-kiss is run from it too.

if "%~1"=="" (
    echo.
    echo Usage: %~nx0 path-to-new-application
    echo.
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
robocopy src\main\backend "%APP%\src\main\backend" /E /XF oauth.db* oauth.ini* >nul
if errorlevel 8 goto :failed
robocopy src\main\frontend "%APP%\src\main\frontend" /E /XD "%CD%\src\main\frontend\kiss" /XF ag-grid-community.min.noStyle.js ckeditor.js >nul
if errorlevel 8 goto :failed
robocopy src\main\precompiled "%APP%\src\main\precompiled" /E >nul
if errorlevel 8 goto :failed
robocopy AI "%APP%\AI" ApplicationDetails.md >nul
if errorlevel 8 goto :failed
for /f "eol=#" %%F in (app-files\files) do copy /y %%F "%APP%" >nul
copy /y app-files\Tasks.java "%APP%\src\main\precompiled\Tasks.java" >nul
type app-files\gitignore >> "%APP%\.gitignore"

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
echo   3. Go to http://localhost:8000 (or your portBase), and log in as kiss with password: password
exit /b 0

:failed
echo.
echo The application was not completed.  Delete %APP% before trying again.
exit /b 1
