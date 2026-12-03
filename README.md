Originally, this is a ray tracer written in Ada (2016) on Linux Mint 21.3, using GNAT 2016, GCC and GNAT Studio
This branch is now a port to Windows 11, using Alire 2.1.1

See https://mlaban.home.xs4all.nl/m_dart/m_dart.html for more information

## Command line

`m_dart` accepts these optional arguments. They may appear in any order.

| Argument | Description |
| --- | --- |
| `--bench` | Run in non-interactive benchmark mode. Skips the "press any key" pauses and the final image save, and prints per-phase timings. |
| `--strategy <name>` | Selects how often the window is presented while plotting. `<name>` is one of the values in the strategy table below. The default is `band8`. |

Without `--bench`, `m_dart` runs the normal interactive render: it pauses
between phases and saves the final image. `--strategy` still applies in that
mode.

Examples:

```powershell
# Normal interactive render, default band8 presentation
.\bin\m_dart.exe

# Non-interactive benchmark, default band8 presentation
.\bin\m_dart.exe --bench

# Benchmark the old per-pixel presentation
.\bin\m_dart.exe --bench --strategy pixel

# Measure the pure compute cost (no window output)
.\bin\m_dart.exe --bench --strategy none
```

Build with the release profile for meaningful numbers; the development profile
is much slower:

```powershell
alr build --release
```

## Plotting strategies

The renderer plots each pixel into the window twice: once as a progressive
preview while tracing, and once with the final tone-mapped colour. A strategy
controls how often the window is presented (`GfxLib_FlushWindow`).

| Strategy | Window presentation | Explicit presents per 800x800 pass | Notes |
| --- | --- | ---: | --- |
| `none` | No window output at all | 0 | Pure compute baseline. The back buffer and `Gfx_Main_Image` are not written, so a saved image would be blank. |
| `pixel` | After every pixel | 640,000 | Reproduces the original behaviour. Slowest; useful as a baseline. |
| `row` | After every row | 801 | Smooth preview, low overhead. |
| `band2` | After every 2 rows | 401 | |
| `band4` | After every 4 rows | 201 | |
| `band8` | After every 8 rows | 101 | **Default.** Good balance between smoothness and overhead. |
| `band16` | After every 16 rows | 51 | |
| `band32` | After every 32 rows | 26 | |
| `last` | Once at the end of the pass | 1 | Least progressive feedback, especially during tone mapping. |

Important: during the **render preview**, the loop calls
`GfxLib_CheckEvent_Waiting` after every row, and that function also flushes the
window. So the preview is effectively presented once per row for every strategy
except `none`; `pixel` simply adds an extra per-pixel flush on top. The banding
mainly affects the **tone-map pass**, which has no event check.

The `*_presents` counters in the benchmark output count only the strategy's
explicit flushes. They do not include the implicit per-row flush done by
`GfxLib_CheckEvent_Waiting`.

## Benchmark output

`--bench` prints lines like:

```
BENCH open_ms=20.57
BENCH render_ms=611.40
BENCH render_presents= 101
BENCH tonemap_ms=307.66
BENCH tonemap_presents= 101
BENCH close_ms=4.71
BENCH total_ms=944.64
```

| Field | Meaning |
| --- | --- |
| `open_ms` | Opening the window and creating the tone map. |
| `render_ms` | The primary-ray loop: sampling, plotting the preview, and filling the tone-map buffer. |
| `render_presents` | Explicit window presents during the render pass (strategy only). |
| `tonemap_ms` | The tone-mapping pass: conversion, gamma correction, and final plotting. |
| `tonemap_presents` | Explicit window presents during the tone-map pass. |
| `close_ms` | Closing the window. |
| `total_ms` | `open` through `close`. The final image save is skipped in benchmark mode, so it is not included. |

The benchmark renders whichever scene is active in `src/m_dart.adb` (currently
`Unclipped_Spheres` at 800x800). Change the active scene call there to
benchmark a different workload.

`Closing_Message` also prints a `Rendering runtime` line. That is the wall-clock
time from `Opening_Message` to the end of the render loop (open + render), not
the full benchmark total.
