@echo off
setlocal

rem The builder is compiled into work\builder.  Its Kiss part comes from the Kiss
rem source if this directory has it, and otherwise from libs\Kiss.jar.

set BUILDER=work\builder
set CLASS=%BUILDER%\Tasks.class
set TASKS=src\main\precompiled\Tasks.java
set KISS=src\main\core\org\kissweb
set SOURCES=%TASKS%
set CP=%BUILDER%
for %%F in (libs\commons-*.jar) do call :addjar %%F

set BUILD=false
if not exist %CLASS% set BUILD=true
for %%F in ("%CLASS%") do set CLASS_TIME=%%~tF
call :check %TASKS%

if exist %KISS%\KissTasks.java (
    call :addsource %KISS%\BuildUtils.java
    call :addsource %KISS%\KissBuildUtils.java
    call :addsource %KISS%\KissTasks.java
    call :addsource %KISS%\KissJar.java
) else (
    call :addjar libs\Kiss.jar
    call :check libs\Kiss.jar
)

if "%BUILD%"=="true" (
    echo Building the builder
    if not exist %BUILDER% mkdir %BUILDER%
    javac -cp "%CP%" %SOURCES% -d %BUILDER%
    if errorlevel 1 exit /b 1
)

java -cp "%CP%" -Dsun.security.pkcs11.enable-solaris=false Tasks %*
exit /b %ERRORLEVEL%

:addjar
set CP=%CP%;%1
exit /b 0

:addsource
set SOURCES=%SOURCES% %1
call :check %1
exit /b 0

:check
for %%F in ("%1") do if "%%~tF" GTR "%CLASS_TIME%" set BUILD=true
exit /b 0
