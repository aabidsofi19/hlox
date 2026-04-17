stack: Boxed IO vector
code: Unboxed Array
expressions.txt : 500000

CPU time in Compilation: 9.32e-4 ms
Return DoubleV NaN
CPU time in Vm: 1498.52232 ms // probably less because of lazy chunk
InterpretOk

## Strict eval of compile
[9 of 9] Linking /home/aabid/code/hlox/dist-newstyle/build/x86_64-linux/ghc-9.8.4/hlox-0.1.0.0/x/hlox/build/hlox/hlox [Objects changed]
221
1500002
CPU time in Compilation: 1166.564826 ms
Return DoubleV NaN
CPU time in Vm: 301.189128 ms
InterpretOk

## Storable Mutable vector for stack
lox/build/hlox/hlox [Objects changed]
221
1500002
CPU time in Compilation: 1172.380546 ms
Return DoubleV NaN
CPU time in Vm: 115.464715 ms
InterpretOk

## Storable vector for constants ( downgrade)
ux/ghc-9.8.4/hlox-0.1.0.0/x/hlox/build/hlox/hlox [Objects changed]
221
1500002
CPU time in Compilation: 1168.853422 ms
Return DoubleV NaN
CPU time in Vm: 342.97759 ms
InterpretOk

## Vector for  constants
❯ time cabal run hlox expressions.txt
221
1500002
CPU time in Compilation: 1162.663227 ms
Return DoubleV NaN
CPU time in Vm: 89.675637 ms
InterpretOk

## Enable strict struct fields ( compile time has increased now because it was lazy prev)
221
1500002
CPU time in Compilation: 1640.33894 ms
Return DoubleV NaN
CPU time in Vm: 41.176995 ms
InterpretOk

## Strict value
[9 of 9] Linking /home/aabid/code/hlox/dist-newstyle/build/x86_64-linux/ghc-9.8.4/hlox-0.1.0.0/x/hlox/build/hlox/hlox [Objects changed]
221
1500002
CPU time in Compilation: 1378.281739 ms
Return DoubleV NaN
CPU time in Vm: 67.12173 ms
InterpretOk
