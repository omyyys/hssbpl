# hssbpl

hssbpl is a Haskell compiler and interpreter for SBPL, a small, statically typed, stack-based language targeting Linux x86-64.

hssbpl bootstraps [**sbplsbpl**, the self-hosted SBPL compiler](https://github.com/omyyys/sbplsbpl). Its repository also contains the language guide and standard library documentation.

To build and run Hello World, install GNU Make, GHC with the `split` package, NASM, and GNU binutils (`ld`).

```sh
make
./hssbpl --run tests/native/hello_world.sbpl
```

Use `--interpret` in place of `--run` to run the program directly. See [examples/](examples/) for larger programs.
