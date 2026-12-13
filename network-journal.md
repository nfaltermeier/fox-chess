# First
* Arch: (768 -> 16)x2 -> 1
* Data: 32M positions (filtered) @ 5K hard nodes (oops) self-generated with HCE. Opening: 4 random moves (per side) from startpos.
* Data filtering: Exclude games where score is >= 3.0 after opening + default Viri filtering
* Activation: screlu
* WDL: Constant 0.75
* LR: 0.001, divide by 10 every 18 superbatches
* Superbatches: 40
* Optimiser: AdamW
* QA: 255, QB: 64, Scale: 400

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 77.11 +/- 26.92, nElo: 113.63 +/- 38.31
LOS: 100.00 %, DrawRatio: 39.24 %, PairsRatio: 2.69
Games: 316, Wins: 147, Losses: 78, Draws: 91, Points: 192.5 (60.92 %)
Ptnml(0-2): [0, 26, 62, 45, 25], WL/DD Ratio: 5.20
LLR: 2.91 (100.5%) (-2.25, 2.89) [0.00, 10.00]
```

# Second
* WDL: Constant 0.4

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 58.72 +/- 21.83, nElo: 88.90 +/- 32.39
LOS: 100.00 %, DrawRatio: 39.82 %, PairsRatio: 2.41
Games: 442, Wins: 160, Losses: 86, Draws: 196, Points: 258.0 (58.37 %)
Ptnml(0-2): [4, 35, 88, 71, 23], WL/DD Ratio: 0.96
LLR: 2.90 (100.2%) (-2.25, 2.89) [0.00, 10.00]
```

# Third
* WDL: Linear from 0.4 to 0.7

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -22.45 +/- 17.30, nElo: -32.50 +/- 24.97
LOS: 0.54 %, DrawRatio: 39.52 %, PairsRatio: 0.72
Games: 744, Wins: 190, Losses: 238, Draws: 316, Points: 348.0 (46.77 %)
Ptnml(0-2): [28, 103, 147, 77, 17], WL/DD Ratio: 1.16
LLR: -2.29 (-101.7%) (-2.25, 2.89) [0.00, 10.00]
```

# Fourth
* LR: Cosine decay from 0.001 to 0.001 * 0.3^5

It seems very likely this does gain some elo, but training a new network is very fast right now and this will probably gain more later. Didn't feel worth it to keep the SPRT running.

VS Second
```
giving up, it seems it is better though. will revisit.
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 1.96 +/- 6.55, nElo: 2.99 +/- 10.02
LOS: 72.09 %, DrawRatio: 41.20 %, PairsRatio: 1.05
Games: 4616, Wins: 1256, Losses: 1230, Draws: 2130, Points: 2321.0 (50.28 %)
Ptnml(0-2): [107, 554, 951, 598, 98], WL/DD Ratio: 0.94
LLR: -0.77 (-34.0%) (-2.25, 2.89) [0.00, 10.00]
```

# Fennec
* Arch: (768 -> 32)x2 -> 1

VS Second
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 93.70 +/- 26.94, nElo: 143.83 +/- 39.32
LOS: 100.00 %, DrawRatio: 35.33 %, PairsRatio: 4.11
Games: 300, Wins: 132, Losses: 53, Draws: 115, Points: 189.5 (63.17 %)
Ptnml(0-2): [1, 18, 53, 57, 21], WL/DD Ratio: 1.65
LLR: 2.91 (100.6%) (-2.25, 2.89) [0.00, 10.00]
```

# Kit
* Data: Add 36M positions (filtered) @ 5K soft nodes self-generated with Fennec

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 53.77 +/- 20.14, nElo: 84.23 +/- 31.02
LOS: 100.00 %, DrawRatio: 41.49 %, PairsRatio: 2.44
Games: 482, Wins: 181, Losses: 107, Draws: 194, Points: 278.0 (57.68 %)
Ptnml(0-2): [5, 36, 100, 80, 20], WL/DD Ratio: 1.56
LLR: 2.95 (102.0%) (-2.25, 2.89) [0.00, 10.00]
```

# Swift
* Arch: (768 -> 64)x2 -> 1

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 82.73 +/- 25.09, nElo: 127.06 +/- 37.04
LOS: 100.00 %, DrawRatio: 37.28 %, PairsRatio: 3.82
Games: 338, Wins: 140, Losses: 61, Draws: 137, Points: 208.5 (61.69 %)
Ptnml(0-2): [3, 19, 63, 64, 20], WL/DD Ratio: 1.33
LLR: 2.90 (100.3%) (-2.25, 2.89) [0.00, 10.00]
```

# Cape
* LR: Cosine decay from 0.001 to 0.001 * 0.3^5
* Superbatches: 80

It is testing two changes at once, but I feel like they make a lot of sense together

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 12.36 +/- 8.85, nElo: 19.16 +/- 13.69
LOS: 99.69 %, DrawRatio: 41.71 %, PairsRatio: 1.19
Games: 2474, Wins: 693, Losses: 605, Draws: 1176, Points: 1281.0 (51.78 %)
Ptnml(0-2): [40, 289, 516, 327, 65], WL/DD Ratio: 0.84
LLR: 2.90 (100.3%) (-2.25, 2.89) [0.00, 10.00]
```

# 0.3 WDL
* WDL: Constant 0.3

```
Results of engine1 vs engine2 (30+0.3, 1t, 64MB, UHO_Lichess_4852_v1.epd):
Elo: -14.05 +/- 12.68, nElo: -24.66 +/- 22.21
LOS: 1.48 %, DrawRatio: 47.87 %, PairsRatio: 0.73
Games: 940, Wins: 228, Losses: 266, Draws: 446, Points: 451.0 (47.98 %)
Ptnml(0-2): [10, 132, 225, 92, 11], WL/DD Ratio: 1.03
LLR: -2.28 (-101.5%) (-2.25, 2.89) [0.00, 10.00]
```

# Tibetan
* WDL: Linear from 0.4 to 0.6

VS Cape
```
Results of engine1 vs engine2 (30+0.3, 1t, 64MB, UHO_Lichess_4852_v1.epd):
Elo: 11.45 +/- 8.06, nElo: 20.02 +/- 14.08
LOS: 99.73 %, DrawRatio: 47.82 %, PairsRatio: 1.23
Games: 2338, Wins: 621, Losses: 544, Draws: 1173, Points: 1207.5 (51.65 %)
Ptnml(0-2): [19, 255, 559, 302, 34], WL/DD Ratio: 0.81
LLR: 2.91 (100.5%) (-2.25, 2.89) [0.00, 10.00]
```

# Tibetan-V2
* Data: Add 77M positions (filtered) @ 5K soft nodes self-generated with Tibetan

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 34.76 +/- 15.87, nElo: 56.70 +/- 25.70
LOS: 100.00 %, DrawRatio: 41.88 %, PairsRatio: 1.79
Games: 702, Wins: 236, Losses: 166, Draws: 300, Points: 386.0 (54.99 %)
Ptnml(0-2): [6, 67, 147, 113, 18], WL/DD Ratio: 1.45
LLR: 2.93 (101.3%) (-2.25, 2.89) [0.00, 10.00]
```

# Corsac
* Arch: (768 -> 128)x2 -> 1

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 86.46 +/- 24.58, nElo: 138.92 +/- 37.83
LOS: 100.00 %, DrawRatio: 31.48 %, PairsRatio: 4.05
Games: 324, Wins: 127, Losses: 48, Draws: 149, Points: 201.5 (62.19 %)
Ptnml(0-2): [2, 20, 51, 75, 14], WL/DD Ratio: 0.89
LLR: 2.92 (101.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Corsac-V2
* Superbatches: 120

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -11.42 +/- 12.09, nElo: -19.19 +/- 20.29
LOS: 3.19 %, DrawRatio: 47.96 %, PairsRatio: 0.83
Games: 1126, Wins: 260, Losses: 297, Draws: 569, Points: 544.5 (48.36 %)
Ptnml(0-2): [23, 137, 270, 120, 13], WL/DD Ratio: 0.73
LLR: -2.25 (-100.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Corsac-V3
* Data: Add 134M positions (filtered) @ 5K soft nodes self-generated with Corsac

VS Corsac
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 46.02 +/- 17.78, nElo: 80.98 +/- 30.89
LOS: 100.00 %, DrawRatio: 46.50 %, PairsRatio: 2.42
Games: 486, Wins: 151, Losses: 87, Draws: 248, Points: 275.0 (56.58 %)
Ptnml(0-2): [2, 36, 113, 80, 12], WL/DD Ratio: 0.71
LLR: 2.89 (100.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal
* Arch: (768 -> 256)x2 -> 1

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 35.75 +/- 16.17, nElo: 60.24 +/- 27.04
LOS: 100.00 %, DrawRatio: 44.79 %, PairsRatio: 1.78
Games: 634, Wins: 209, Losses: 144, Draws: 281, Points: 349.5 (55.13 %)
Ptnml(0-2): [2, 61, 142, 94, 18], WL/DD Ratio: 1.25
LLR: 2.89 (100.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V2
* Superbatches: 100

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -0.79 +/- 6.24, nElo: -1.29 +/- 10.25
LOS: 40.24 %, DrawRatio: 45.38 %, PairsRatio: 0.97
Games: 4416, Wins: 1118, Losses: 1128, Draws: 2170, Points: 2203.0 (49.89 %)
Ptnml(0-2): [69, 542, 1002, 520, 75], WL/DD Ratio: 0.81
LLR: -2.30 (-102.3%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V3
* WDL: Linear from 0.4 to 0.7

VS Bengal
```
Results of engine1 vs engine2 (30+0.3, 1t, 64MB, UHO_Lichess_4852_v1.epd):
Elo: 8.94 +/- 6.79, nElo: 15.44 +/- 11.71
LOS: 99.51 %, DrawRatio: 46.80 %, PairsRatio: 1.19
Games: 3380, Wins: 898, Losses: 811, Draws: 1671, Points: 1733.5 (51.29 %)
Ptnml(0-2): [35, 376, 791, 443, 45], WL/DD Ratio: 0.86
LLR: 2.91 (100.8%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V4
* Data filtering: Add fen skipping with 50% chance

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -4.86 +/- 8.96, nElo: -8.12 +/- 14.96
LOS: 14.36 %, DrawRatio: 45.08 %, PairsRatio: 0.95
Games: 2072, Wins: 530, Losses: 559, Draws: 983, Points: 1021.5 (49.30 %)
Ptnml(0-2): [36, 256, 467, 255, 22], WL/DD Ratio: 0.98
LLR: -2.25 (-100.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V5
* Superbatches: 60

VS Bengal-V3
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -4.79 +/- 8.90, nElo: -8.00 +/- 14.85
LOS: 14.55 %, DrawRatio: 46.15 %, PairsRatio: 0.87
Games: 2102, Wins: 531, Losses: 560, Draws: 1011, Points: 1036.5 (49.31 %)
Ptnml(0-2): [27, 275, 485, 228, 36], WL/DD Ratio: 0.91
LLR: -2.26 (-100.5%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V6
* Add a finetuning stage
    * Superbatches: 5
    * WDL: 1
    * LR: 0.00025 * 0.3^5
    * Data: Only the positions generated earlier with Corsac

VS Bengal-V3
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -6.68 +/- 9.82, nElo: -11.19 +/- 16.44
LOS: 9.11 %, DrawRatio: 46.74 %, PairsRatio: 0.89
Games: 1716, Wins: 428, Losses: 461, Draws: 827, Points: 841.5 (49.04 %)
Ptnml(0-2): [29, 213, 401, 192, 23], WL/DD Ratio: 0.90
LLR: -2.30 (-102.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Bengal-V7
* Add a finetuning stage
    * Superbatches: 8
    * WDL: 0.85
    * LR: Linear decay from 0.001 * 0.3^5 to 0.001 * 0.3^7
    * Data: Only the positions generated earlier with Corsac

VS Bengal-V3
```
Results of engine1 vs engine2 (40+0.4, 1t, 64MB, UHO_Lichess_4852_v1.epd):
Elo: -2.27 +/- 6.58, nElo: -4.36 +/- 12.63
LOS: 24.94 %, DrawRatio: 51.69 %, PairsRatio: 0.97
Games: 2906, Wins: 612, Losses: 631, Draws: 1663, Points: 1443.5 (49.67 %)
Ptnml(0-2): [19, 337, 751, 336, 10], WL/DD Ratio: 0.52
LLR: -2.25 (-100.0%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford
* Arch: (768 -> 256)x2 -> 1x8 (added output buckets)

VS Bengal-V3
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 9.92 +/- 7.37, nElo: 16.69 +/- 12.40
LOS: 99.58 %, DrawRatio: 44.26 %, PairsRatio: 1.17
Games: 3014, Wins: 814, Losses: 728, Draws: 1472, Points: 1550.0 (51.43 %)
Ptnml(0-2): [28, 359, 667, 405, 48], WL/DD Ratio: 0.88
LLR: 2.92 (101.0%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford-V2
* Data: Add 66M positions (filtered) @ 5K soft nodes self-generated with Blanford

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 9.99 +/- 7.52, nElo: 16.26 +/- 12.24
LOS: 99.54 %, DrawRatio: 43.60 %, PairsRatio: 1.13
Games: 3096, Wins: 859, Losses: 770, Draws: 1467, Points: 1592.5 (51.44 %)
Ptnml(0-2): [33, 376, 675, 397, 67], WL/DD Ratio: 0.95
LLR: 2.90 (100.2%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford-V3
* Data: Remove the old 32M positions (filtered) @ 5K hard nodes self-generated with HCE

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -3.52 +/- 8.22, nElo: -5.75 +/- 13.44
LOS: 20.06 %, DrawRatio: 43.93 %, PairsRatio: 0.97
Games: 2568, Wins: 656, Losses: 682, Draws: 1230, Points: 1271.0 (49.49 %)
Ptnml(0-2): [48, 317, 564, 323, 32], WL/DD Ratio: 0.91
LLR: -2.29 (-101.6%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford-V4
* Data: Add 265M positions (filtered) @ 5K soft nodes self-generated with Blanford-V2

VS Blanford-V2
```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 9.51 +/- 7.15, nElo: 15.87 +/- 11.94
LOS: 99.54 %, DrawRatio: 45.54 %, PairsRatio: 1.16
Games: 3254, Wins: 889, Losses: 800, Draws: 1565, Points: 1671.5 (51.37 %)
Ptnml(0-2): [36, 374, 741, 417, 59], WL/DD Ratio: 0.91
LLR: 2.93 (101.4%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford-V5
* Data: Interleave data from all data generation runs instead of loading from separate files for each run

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: -2.88 +/- 7.72, nElo: -4.84 +/- 12.94
LOS: 23.18 %, DrawRatio: 46.21 %, PairsRatio: 0.98
Games: 2770, Wins: 699, Losses: 722, Draws: 1349, Points: 1373.5 (49.58 %)
Ptnml(0-2): [48, 328, 640, 337, 32], WL/DD Ratio: 0.87
LLR: -2.26 (-100.2%) (-2.25, 2.89) [0.00, 10.00]
```

# Blanford-V6
* Superbatches: 160

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 20.30 +/- 11.38, nElo: 35.45 +/- 19.81
LOS: 99.98 %, DrawRatio: 45.85 %, PairsRatio: 1.54
Games: 1182, Wins: 331, Losses: 262, Draws: 589, Points: 625.5 (52.92 %)
Ptnml(0-2): [12, 114, 271, 181, 13], WL/DD Ratio: 0.84
LLR: 2.91 (100.8%) (-2.25, 2.89) [0.00, 10.00]
```

# Ruppell
* Arch: (768 -> 512)x2 -> 1x8

```
Results of engine1 vs engine2 (40+0.4, 1t, 64MB, UHO_Lichess_4852_v1.epd):
Elo: 20.75 +/- 11.28, nElo: 38.66 +/- 20.96
LOS: 99.99 %, DrawRatio: 46.78 %, PairsRatio: 1.55
Games: 1056, Wins: 294, Losses: 231, Draws: 531, Points: 559.5 (52.98 %)
Ptnml(0-2): [4, 106, 247, 165, 6], WL/DD Ratio: 0.90
LLR: 2.89 (100.1%) (-2.25, 2.89) [0.00, 10.00]
```

# Pale
* Arch: (768hm -> 512)x2 -> 1x8
* Implement Horizontal Mirroring to keep the king in files a-d

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 15.85 +/- 7.46, nElo: 26.92 +/- 12.65
LOS: 100.00 %, DrawRatio: 45.51 %, PairsRatio: 1.35
Games: 2896, Wins: 815, Losses: 683, Draws: 1398, Points: 1514.0 (52.28 %)
Ptnml(0-2): [30, 306, 659, 408, 45], WL/DD Ratio: 0.93
LLR: 2.91 (100.5%) (-2.25, 2.89) [0.00, 5.00]
```

# Pale-V2
* Data: Add 322M positions (filtered) @ 5K soft nodes self-generated with Pale with a pre-filtering breakdown of
    * 128M following previous settings
    * 32M starting from positions in UHO_Lichess_4852_v1.epd (nElo: -10.01 +/- 10.32 @ 8+0.08) versus a net with 32M positions generated normally
    * 32M with a low score threshold for draw adjudication (nElo: -5.00 +/- 7.96 @ 8+0.08). I didn't account for more positions getting filtered from this dataset, which may have caused the elo loss.
    * 330M with a higher score threshold for draw adjudication (nElo: 3.74 +/- 4.22 @ 8+0.08) with 130M positions before filtering for net vs 128M positions generated normally. This will be my standard for datagen going forward.

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 17.15 +/- 7.78, nElo: 29.30 +/- 13.26
LOS: 100.00 %, DrawRatio: 45.45 %, PairsRatio: 1.40
Games: 2636, Wins: 741, Losses: 611, Draws: 1284, Points: 1383.0 (52.47 %)
Ptnml(0-2): [27, 273, 599, 381, 38], WL/DD Ratio: 0.90
LLR: 2.89 (100.1%) (-2.25, 2.89) [0.00, 5.00]
```

# Arctic
* Arch: (768 -> 768)x2 -> 1x8

```
Results of engine1 vs engine2 (8+0.08, 1t, 16MB, UHO_Lichess_4852_v1.epd):
Elo: 6.43 +/- 4.37, nElo: 11.05 +/- 7.51
LOS: 99.80 %, DrawRatio: 46.53 %, PairsRatio: 1.12
Games: 8214, Wins: 2165, Losses: 2013, Draws: 4036, Points: 4183.0 (50.93 %)
Ptnml(0-2): [86, 948, 1911, 1052, 110], WL/DD Ratio: 0.88
LLR: 2.91 (100.6%) (-2.25, 2.89) [0.00, 5.00]
```
