#!/bin/bash

gcc test.c \
-I$(ghc --print-libdir)/include \
-I/usr/lib/ghc/lib/x86_64-linux-ghc-9.4.7/rts-1.0.2/include \
-Llib \
-lcontractor \
-lHSrts-1.0.2-ghc9.6.7 \
-Wl,-rpath,./lib \
-o ctest 
if [[ -f ./ctest ]]; then
./ctest
else
echo "There was a problem compiling the project"
fi