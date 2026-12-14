@echo off
cd /d "%~dp0"

echo ============================================
echo   Hearing Loss Risk Prediction Web App
echo   CHARLS + NHANES ML Models
echo ============================================
echo.

where Rscript >nul 2>nul
if %ERRORLEVEL% EQU 0 goto CHECK_PKGS

for /f "delims=" %%i in ('powershell -command "$p=(Get-ItemProperty 'HKLM:\SOFTWARE\R-core\R' 'InstallPath' -ErrorAction SilentlyContinue).InstallPath;if($p){Write-Output $p}"') do set R_HOME=%%i
if defined R_HOME if exist "%R_HOME%\bin\x64\Rscript.exe" set "R_SCRIPT=%R_HOME%\bin\x64\Rscript.exe" & goto CHECK_PKGS_CUSTOM

for /f "delims=" %%i in ('powershell -command "$p=(Get-ItemProperty 'HKCU:\SOFTWARE\R-core\R' 'InstallPath' -ErrorAction SilentlyContinue).InstallPath;if($p){Write-Output $p}"') do set R_HOME=%%i
if defined R_HOME if exist "%R_HOME%\bin\x64\Rscript.exe" set "R_SCRIPT=%R_HOME%\bin\x64\Rscript.exe" & goto CHECK_PKGS_CUSTOM

for %%v in (R-4.6.3 R-4.6.2 R-4.6.1 R-4.6.0 R-4.5.3 R-4.5.2 R-4.5.1 R-4.5.0 R-4.4.3 R-4.4.2 R-4.4.1 R-4.4.0 R-4.3.3 R-4.3.2 R-4.3.1 R-4.3.0 R-4.2.3 R-4.2.2 R-4.2.1 R-4.2.0 R-4.1.3 R-4.1.2 R-4.1.1 R-4.1.0) do (
  if exist "C:\Program Files\R\%%v\bin\x64\Rscript.exe" set "R_SCRIPT=C:\Program Files\R\%%v\bin\x64\Rscript.exe" & goto CHECK_PKGS_CUSTOM
  if exist "D:\Program Files\R\%%v\bin\x64\Rscript.exe" set "R_SCRIPT=D:\Program Files\R\%%v\bin\x64\Rscript.exe" & goto CHECK_PKGS_CUSTOM
)

echo R not found. Install from: https://cran.r-project.org/
pause
exit /b 1

:INSTALL_CMD
"%R_SCRIPT%" -e "repos <- c('https://cloud.r-project.org','https://cran.rstudio.com','https://cran.csie.ntu.edu.tw','https://cran.uni-muenster.de'); pkgs <- c('plumber','mlr3','mlr3learners','mlr3pipelines','data.table','jsonlite'); for(p in pkgs){if(!requireNamespace(p,quietly=TRUE)){cat('Installing',p,'\n'); tryCatch(install.packages(p,repos=repos,quiet=TRUE), error=function(e){cat('Retry',p,'with different mirror\n'); install.packages(p,repos='https://cloud.r-project.org',quiet=TRUE)})}}"
goto %1

:CHECK_PKGS_CUSTOM
"%R_SCRIPT%" -e "if(!requireNamespace('plumber',quietly=TRUE)){cat('Need to install R packages. This may take a few minutes...\n')}"
"%R_SCRIPT%" -e "for(p in c('plumber','mlr3','mlr3learners','mlr3pipelines','data.table','jsonlite')){if(!requireNamespace(p,quietly=TRUE)){cat('\nMissing:',p,'\n')}}"
"%R_SCRIPT%" -e "missing <- c(); for(p in c('plumber','mlr3','mlr3learners','mlr3pipelines','data.table','jsonlite')){if(!requireNamespace(p,quietly=TRUE)){missing <- c(missing,p)}}; if(length(missing)>0){cat('Installing',length(missing),'packages...\n'); repos <- c('https://cloud.r-project.org','https://cran.rstudio.com','https://cran.csie.ntu.edu.tw'); for(p in missing){cat('  ',p,'\n'); install.packages(p,repos=repos,quiet=TRUE)}}"
"%R_SCRIPT%" -e "suppressMessages(library(plumber)); pr <- plumber::plumb('backend/plumber.R'); pr$run(host='0.0.0.0', port=8000, swagger=FALSE)"
pause
exit /b 0

:CHECK_PKGS
Rscript -e "if(!requireNamespace('plumber',quietly=TRUE)){cat('Need to install R packages. This may take a few minutes...\n')}"
Rscript -e "missing <- c(); for(p in c('plumber','mlr3','mlr3learners','mlr3pipelines','data.table','jsonlite')){if(!requireNamespace(p,quietly=TRUE)){missing <- c(missing,p)}}; if(length(missing)>0){cat('Installing',length(missing),'packages...\n'); repos <- c('https://cloud.r-project.org','https://cran.rstudio.com','https://cran.csie.ntu.edu.tw'); for(p in missing){cat('  ',p,'\n'); install.packages(p,repos=repos,quiet=TRUE)}}"
:RUN
Rscript -e "suppressMessages(library(plumber)); pr <- plumber::plumb('backend/plumber.R'); pr$run(host='0.0.0.0', port=8000, swagger=FALSE)"
pause
