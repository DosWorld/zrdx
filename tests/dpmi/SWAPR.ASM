; Disk error injection (task 138, SWAPFAIL build, /S72h): the
; 3rd page read fails; that is fatal for the client (exit
; status FFh natively, the test checks errorlevel >= 1),
; the register dump is printed and the swap file is deleted.
%define TITLE 'SWAPR read failure'
%include "SWAPT.ASM"
