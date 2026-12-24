# hssbpl

hssbpl is a Haskell compiler and interpreter for SBPL, a small, statically typed, stack-based language targeting Linux x86-64.

hssbpl used to bootstrap [**sbplsbpl**, the self-hosted SBPL compiler](https://github.com/omyyys/sbplsbpl). Its repository also contains the language guide and standard library documentation.

To build and run Hello World, install GNU Make, GHC with the `split` package, NASM, and GNU binutils (`ld`).

```sh
make
./hssbpl --run tests/native/hello_world.sbpl
```

See [sbplsbpl](https://github.com/omyyys/sbplsbpl) for more on the language.
