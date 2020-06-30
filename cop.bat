@echo off
cd\sistema
del prestamo.ex9
ren prestamo.ex8 prestamo.ex9
ren prestamo.ex7 prestamo.ex8
ren prestamo.ex6 prestamo.ex7
ren prestamo.ex5 prestamo.ex6
ren prestamo.ex4 prestamo.ex5
ren prestamo.ex3 prestamo.ex4
ren prestamo.ex2 prestamo.ex3
ren prestamo.ex1 prestamo.ex2
ren prestamo.exe prestamo.ex1
cd\vol2\sistema
xcopy prestamo.exe f:\sistema
