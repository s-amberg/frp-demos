export GHC_REAL="$HOME/opt/ghc-7.2.2/bin/ghc"
export GHC_PKG="$HOME/opt/ghc-7.2.2/bin/ghc-pkg"
export WX_PREFIX="$HOME/opt/wxWidgets-2.8.12"
export LD_REAL="${LD_REAL:-/usr/bin/ld}"
export LD_WRAPPER="$HOME/opt/ghc-7.2.2/bin/ld-nopie"

export PATH="$WX_PREFIX/bin:$HOME/opt/cabal-1.22/bin:$HOME/opt/ghc-7.2.2/bin:$PATH"
export PKG_CONFIG_PATH="$WX_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
export LD_LIBRARY_PATH="$WX_PREFIX/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

GMP_LIB="$(find "$HOME/opt/legacy-gmp" -name 'libgmp.so.3*' -print -quit)"
if [ -n "$GMP_LIB" ]; then
  export LD_LIBRARY_PATH="$(dirname "$GMP_LIB")${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
fi
export GHC="$HOME/opt/ghc-7.2.2/bin/ghc-nopie"

cat > "$LD_WRAPPER" <<EOF
#!/bin/sh
for arg do
  if [ "\$arg" = "-r" ]; then
    exec "$LD_REAL" -no-pie "\$@"
  fi
done
exec /usr/bin/gcc -no-pie "\$@"
EOF
chmod +x "$LD_WRAPPER"
printf '#!/bin/sh\nexec "%s" -pgml "%s" -optl-no-pie "$@"\n' "$GHC_REAL" "$LD_WRAPPER" > "$GHC"
chmod +x "$GHC"
