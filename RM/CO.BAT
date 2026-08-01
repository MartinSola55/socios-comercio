@echo off
cls
:n
n  %1.cbl
cls
ask "compila..? (s/n):",sn
if errorlevel = 2 goto rotar
CLS
ECHO "COMPILANDO ------>" %1
rmcobol %1 > err
lk err
cls
ask "hay errores...? (s/n):",sn
if errorlevel = 2 goto rotar
goto n
:rotar
shift
if exist %1.cbl goto n
cls

