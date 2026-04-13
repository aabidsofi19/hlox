#! /bin/bash

cabal build exe:hlox \
        --enable-profiling \
        --enable-executable-profiling \
        --ghc-options="-fprof-auto -rtsopts"

time /home/aabid/code/hlox/dist-newstyle/build/x86_64-linux/ghc-9.8.4/hlox-0.1.0.0/x/hlox/build/hlox/hlox ./expressions.txt  +RTS -p -s
