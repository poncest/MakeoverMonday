# Data sources and availability

The data used in this repository comes from third parties and follows its
original sources' terms. The license for my code and charts doesn't cover it.

The files below are not included here. This page says where the data comes
from and how to get it.

## New Year's resolution tweets

| | |
|---|---|
| File | `data/2026/New_Year_Resolutions.csv` |
| Used in | `2026/Week_50/` |
| Source | CrowdFlower, "Data for Everyone", via [Kaggle](https://www.kaggle.com/datasets/andrewmvd/new-years-resolutions) (MakeoverMonday 2026, week 50) |
| Available | Yes: download it from Kaggle and save it at the path above |
| Check | MD5 `2448821780ac0217199cf2b71d1ee3e4` |
| Limits | The file holds full posts written by other people. X's guidance for its data is to share post IDs, not full posts |

## Himalayan expeditions

| | |
|---|---|
| Files | `data/2026/himalayan_members.csv`<br>`data/2026/himalayan_expeditions.csv`<br>`data/2026/himalayan_peaks.csv` |
| Used in | `2026/Week_48/` |
| Source | [The Himalayan Database](https://www.himalayandatabase.com/), as published by [TidyTuesday, 2020-09-22](https://github.com/rfordatascience/tidytuesday/tree/main/data/2020/2020-09-22) (MakeoverMonday 2026, week 48) |
| Available | Yes: download `members.csv`, `expeditions.csv` and `peaks.csv` from TidyTuesday, add `himalayan_` to each name and save them at the paths above. The values are identical |
| Limits | The Himalayan Database sets its own terms for republishing its data |
