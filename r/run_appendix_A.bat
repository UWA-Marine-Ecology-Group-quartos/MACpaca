@echo off
cd /d E:\MACpaca
set RBIN=C:\Users\00116487\AppData\Local\Programs\R\R-4.5.1\bin
set PATH=%RBIN%;%PATH%
set QUARTO_R=%RBIN%
"%RBIN%\Rscript.exe" r\run_appendix_A.R
echo.
echo Done - see r\run_appendix_A_log.txt
pause
