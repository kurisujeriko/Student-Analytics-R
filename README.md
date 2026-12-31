# Student Performance & Academic Analytics System (R)

Final Project for R Programming, PUP Manila (BSCS 4-1).

A menu-driven program in R that manages student records in a data.frame with 10 columns.
It can add, view, search/filter, update and delete records, save and load them from a CSV file,
compute summary statistics, and make two ggplot2 charts.

## Members
- DAVID, Abdurasheed
- RAMIRO, John Ronie
- ACO, Cris Jericho DL.
- RITO, Thaddeus Simon O.
- SANTIAGO, Coleen C.

## How to run
1. Open RStudio and install the packages once: `install.packages(c("dplyr", "ggplot2"))`
2. Set the working directory to this folder.
3. Run `source("main.R")` in the Console. The menu shows up.

## Menu
| Option | Function |
| --- | --- |
| 1 | Add Record |
| 2 | View All Records |
| 3 | Search / Filter (by Program or Remarks) |
| 4 | Update Grades |
| 5 | Delete Record |
| 6 | Summary Statistics |
| 7 | Generate Plots (saved in `plots/`) |
| 8 | Save to CSV |
| 9 | Load from CSV |
| 0 | Exit |

## Files
- `main.R`: the whole program
- `student_records.csv`: exported records
