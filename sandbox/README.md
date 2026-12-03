This directory contains a sandbox to manually test and profile pubgrub.

## Quickstart

```bash
cp sandbox.hs.tmpl sandbox.hs

cabal build sandbox

# Measure runtime
hyperfine 'cabal run sandbox'

# Generate profile report
cabal run sandbox --ghc-options='-fprof-auto-exported' -- +RTS -p
```
