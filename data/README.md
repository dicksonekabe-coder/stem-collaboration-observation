# Data

The data are **not included** in this repository. They contain observer names
and student initials collected under IRB protocol collected under an IRB-approved protocol at Ball State University, and they cannot be shared publicly. Requests for
de-identified data can be sent to the corresponding author.

To reproduce the analysis, place these files in the folders below:

|Folder|File|Description|
|-|-|-|
|`data/raw/`|`STEM-collaborative-zoom-observation\_February\_16\_2026\_111.xlsx`|Qualtrics export, 149 sessions x 121 columns|
|`data/raw/`|`Cleaned\_sheet\_5.xlsx`|Team's working sheet; supplies the group/team codes|
|`data/private/`|lookup files|Observer-to-code key and student-initial harmonization (see below)|

`data/clean/` is filled by the scripts (`step02\_long.rds` ... `step10\_rq5.rds`).

## Private lookup files

Cleaning (Step 3) recodes observer names to codes (Obs1-Obs7) and harmonizes
student initials into anonymous student IDs. Because those mappings contain
names and initials, they are kept in `data/private/` and read in by Step 3
rather than written into the code:

* `data/private/observer\_key.csv`: columns `observer\_raw`, `observer\_code`
* `data/private/initials\_key.csv`: columns `group\_team`, `initials\_raw`, `initials\_clean`

