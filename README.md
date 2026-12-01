# aoc26

## Build steps

First, ensure the library dependences are pulled:
```
futhark pkg sync
```

Then, using a preprocessor convert the text input files to futhark binary input data similar to [athas/aoc22](<https://github.com/athas/aoc22>):
```bash
# alternatively `futhark opencl 01.fut` for a gpu backend
futhark c 01.fut
cat inputs/01.example.in | python ./scripts/txt2fut.py | ./01
```
