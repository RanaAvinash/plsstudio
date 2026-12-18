@echo off
rem Starts PLS Studio with the R that ships with it. Close this window to stop the app.
setlocal
set "APPDIR=%~dp0"
rem Use only the bundled R library, never packages from another R installation.
set "R_LIBS="
set "R_LIBS_SITE="
set "R_LIBS_USER=%APPDIR%user-library"
set "R_PROFILE_USER=%APPDIR%no-profile"
set "R_ENVIRON_USER=%APPDIR%no-environ"
title PLS Studio
echo Starting PLS Studio. Your web browser will open in a few seconds.
echo Keep this window open while you work. Close it to stop PLS Studio.
"%APPDIR%R\bin\Rscript.exe" --no-init-file -e "shiny::runApp(plsstudio::run_app(), launch.browser = TRUE)"
if errorlevel 1 (
  echo.
  echo PLS Studio stopped with an error. The message above says why.
  pause
)
