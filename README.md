# GaleJump

[![CI](https://github.com/birthdates/galejump/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/galejump/actions/workflows/ci.yml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE)

A deterministic 2D precision platformer written in **pure Haskell** featuring tight **coyote-time & jump-buffer physics**, an integrated **undo/redo level editor**, and a **rollback / ghost-sync multiplayer engine** — all with zero external Hackage dependencies.

![GaleJump preview](assets/preview.svg)

## Why I built this

Most platformer demos skip the game-feel details that make movement crisp and the networking guarantees that make multiplayer fair. **GaleJump** combines both in a pure, deterministic functional core: every simulation frame is a pure function `Input -> World -> World`, making 115ms coyote-time, 125ms jump-buffering, wall-slides, air-dashes, and rollback rewind-and-replay trivial to test, benchmark, and verify.

## Features

| Feature | Description |
| :--- | :--- |
| **Tight 60Hz Physics** | 115ms coyote time, 125ms jump buffer, wall slides, wall jumps, springs, and air dash |
| **Rollback Netcode** | Snapshot history buffer with late-input rewind, deterministic replay, and RTT/rollback metrics |
| **Integrated Level Editor** | In-app tile editor (`e`), 8-tile palette (`1`–`8`), undo/redo stacks (`u`/`y`), and `.gjl` persistence |
| **Zero Dependencies** | Uses only GHC standard libraries (`base`, `containers`, `directory`, `filepath`, `time`) |
| **Live Demo & Help** | Preloaded `Skyline Sprint` & `Coyote Chasm` levels, `--demo` ghost race, and `?` help overlay |

## Quick Start

```bash
# Play immediately with the preloaded Skyline Sprint level
make run

# Run the scripted rollback + ghost-sync demo
make demo

# Open the integrated level editor
make editor

# Run the full test suite and benchmark
make test
make bench
```

## Benchmarks

Measured on Apple Silicon (`ghc 9.14.1 -O1`) via `cabal run galejump -- --bench`:

| Workload | Iterations | Elapsed | Throughput |
| :--- | ---: | ---: | ---: |
| Deterministic Physics | 100,000 frames | 24 ms | **4,090,481 frames/sec** |
| Rollback Engine (7 rewinds) | 5,000 frames | 10 ms | **490,148 frames/sec** |

## License

Licensed under the [GNU General Public License v3.0](LICENSE).
