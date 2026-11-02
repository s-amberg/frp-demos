# FruitDemo

## setup

install ghc 7.2.2 and cabal 1.2.2

### install

```shell
cabal --config-file="$HOME/.cabal/cabal-1.22.config" \
  install --only-dependencies \
  --with-compiler="$GHC" \
  --with-hc-pkg="$GHC_PKG" \
  --disable-library-profiling \
  --disable-shared \
  --force-reinstalls
```

### build

cabal --config-file="$HOME/.cabal/cabal-1.22.config"   build

### run

source setup.sh
cabal --config-file="$HOME/.cabal/cabal-1.22.config"  run
