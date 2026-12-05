# aoc26

![Tests](https://github.com/OWNER/aoc26/actions/workflows/test.yml/badge.svg)

Advent of Code 2026 solutions in Futhark.

## Build steps

First, ensure the library dependences are pulled:
```
futhark pkg sync
```

Then, using a preprocessor convert the text input files to futhark binary input data similar to [athas/aoc22](<https://github.com/athas/aoc22>):
```bash
# alternatively `futhark multicore 01.fut` for using multiple cores
futhark c 01.fut
cat inputs/01.example.in | python ./txt2fut.py | ./01
```
