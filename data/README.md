# Data / Dados

| File | Rows | Content |
|---|---|---|
| `raw/results.csv` | 25,220 | one row per driver per race |
| `raw/races.csv` | 1,058 | season, round and Grand Prix name |
| `raw/drivers.csv` | 853 | drivers |
| `raw/constructors.csv` | 211 | teams |
| `raw/status.csv` | 137 | finishing status (Finished, Engine, Collision...) |

- **Source:** Ergast Developer API (1950 to mid-2021), downloaded from [TidyTuesday, 2021-09-07](https://github.com/rfordatascience/tidytuesday/tree/main/data/2021/2021-09-07). Files are unmodified.
- **Licence:** Ergast database, [CC BY-NC-SA 3.0](https://creativecommons.org/licenses/by-nc-sa/3.0/) (attribution, non-commercial, share alike).
- Missing values are written as `\N`, so the script reads them with `na.strings="\\N"`.
