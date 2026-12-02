# Advent of Code

My solutions, kept mostly so I can go back and see how I approached a puzzle (or how badly I approached it). There's no shared build system or runner across the years; each day is self-contained and gets run by hand.

## Layout

```
2024/   Haskell
2025/   Go
2026/   Go, in progress
```

Inside a year it's `day_NN` folders, one per puzzle. Days I rewrote or revisited have a `v1/`, `v2/` subfolder, otherwise the source just sits at the top of the day folder.

Inputs are named `input1.txt` / `input2.txt` for the two parts, or just `input.txt` where I didn't bother splitting them. They're my own puzzle inputs. Fine to look at, but you'll need to drop in yours to actually run anything.

## Running

### Haskell (2024)

Most days read `input.txt` from the working directory:

```
cd 2024/day_01
runghc src_v1.hs
```

Days 5, 6, and 7 are the exceptions. Their input lives in a Haskell module (`Input.hs`) instead of a text file, imported by `src.hs`, so the two files need to stay together.

### Go (2025, 2026)

Newer days take an `-input` flag, usually defaulting to `./input.txt`:

```
cd 2025/day_12
go run src.go -input input1.txt
```

Older ones hardcode `input.txt`, so copy or rename the file you want to use first:

```
cd 2025/day_02/v1
go run src.go
```

Days with a `go.mod` also run under `go test`; day 12 is the only one with real tests, covering the matrix rotation and shape-fitting helpers.

## Odds and ends

- Both parts are usually solved in the same file, with part 2 printed after part 1.
- Some of the 2025 code was tidied up after the fact and isn't guaranteed to line up with the answer I originally submitted.
- `.out` files are ignored, in case I ever get around to dumping results to disk.
