# wec
wav echo effect

Usage

```
tone -t 0.33 300 | wec -t 1 -c 3 -p 50 | aplay
```

Install

```
cabal install wec
```

Development

```
cabal build
cabal haddock
cabal run wec -- --help
```
