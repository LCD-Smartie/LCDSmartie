# LCD Smartie 2x skin artwork

Enable **Program Settings → Window and title → Double window size** and apply the change.

Each skin can provide optional high-resolution bitmaps beside its existing files. Add `@2x` before the `.bmp` extension. For example, the normal `setup_up.bmp` has a corresponding `setup_up@2x.bmp`.

The default skin includes a complete set of editable, nearest-neighbour enlarged templates. Replace these with native high-resolution artwork while preserving the original field names and dimensions. The standard bitmaps continue to support the 1x mode.

| Asset | Standard size | 2x size |
|---|---:|---:|
| `logo.bmp` | 28 × 27 | 56 × 54 |
| `setup_up.bmp`, `setup_down.bmp`, `hide_up.bmp`, `hide_down.bmp` | 34 × 16 | 68 × 32 |
| `bar_left.bmp` | 93 × 27 | 186 × 54 |
| `bar_middle.bmp` | 200 × 27 | 400 × 54 |
| `bar_right.bmp` | 90 × 27 | 180 × 54 |
| `big_arrow_left_*.bmp`, `big_arrow_right_*.bmp` | 16 × 64 | 32 × 128 |
| `small_arrow_left_*N.bmp`, `small_arrow_right_*N.bmp` | 16 × 16 | 32 × 32 |

Use the same filenames for the up and down states, including the row number before `@2x`. The main window stretches the middle strip horizontally and the large arrows vertically to accommodate different LCD dimensions. Small arrow artwork for the first eight rows repeats on longer screens. You can also supply individual row artwork up to row 32.

The existing `colors.cfg` controls the palette for both sizes, and `smartie.ico` remains the tray icon. When high-resolution artwork is unavailable or invalid, Smartie scales the existing bitmap automatically. If that bitmap is also unavailable, it loads the corresponding embedded artwork. The 2x preference is stored in each configuration file. Smartie uses 1x automatically when the 2x layout cannot fit the current monitor.
