@echo off
REM Turns this clone of Kiss into the beginning of your new application.  Kiss itself
REM becomes libs\Kiss.jar, and things you likely do not want as part of your
REM application are removed.  It also disconnects from GitHub so
REM that your application can be associated with your own SCMS.
REM
REM To update your application with a new Kiss release, run upgrade-kiss from
REM another clone of Kiss.  (See the manual.)

if not exist src\main\core\org\kissweb\KissTasks.java (
    echo This is not a clone of Kiss.
    exit /b 1
)
if exist work\Kiss.jar del /f /q work\Kiss.jar
if exist work\Kiss-sources.jar del /f /q work\Kiss-sources.jar
call bld jar
if not exist work\Kiss-sources.jar (
    echo Kiss.jar could not be built.  Nothing was changed.
    exit /b 1
)
copy /y work\Kiss.jar libs >nul
copy /y work\Kiss-sources.jar . >nul
copy /y app-files\Tasks.java src\main\precompiled\Tasks.java >nul
type app-files\gitignore >> .gitignore

REM What is in Kiss.jar
for %%D in (src\main\core src\main\frontend\kiss src\test\core\org work) do rmdir /s /q %%D
del /f /q AI\KnowledgeBase.md src\main\frontend\lib\ag-grid-community.min.noStyle.js src\main\frontend\lib\ckeditor.js

for %%D in (.git .github manual book tutorial notes app-files) do if exist %%D rmdir /s /q %%D
del /f /q upgrade-kiss* convert-to-jar CONTRIBUTING.md README.md LICENSE.txt Changes.txt OAuth.md

REM Unpack the parts of Kiss that must be on disk
call bld libs
del /f /q new-app & del /f /q new-app.cmd
