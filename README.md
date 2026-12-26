# Do Chess Openings Really Matter at Every Rating?

The R code and data behind our term project for CTIS 365 (Applied Data Analysis) at Bilkent University, by Yusuf Yarımbaş and Elif Kurugül, Fall 2026–2027.

- [Read the blog](https://www.yusufyarimbas.com/blog/chess-openings/index.html)
- [Project page](https://www.yusufyarimbas.com/en/projects/chess-openings)
- [Download the CSV](https://github.com/YusuY61/chess-openings/releases/download/v1.0.0/lichess_2025_9blok_all.zip) (571 MB zip, 2.7 GB after you unzip it)

## Files

| File | What it does |
|---|---|
| `Script.R` | Filters the games, then makes the five tables and Figures 1–9 in the blog |
| `Graphical_Abstract.R` | Draws the graphical abstract from the results of `Script.R` |
| `data_preparation/01_select_and_download.R` | Picks one Lichess file at random for each month from January to September 2025 and downloads it |
| `data_preparation/02_convert_to_csv.R` | Puts all the games in those nine files into one CSV |

## How to run it

1. Unzip the download and put `lichess_2025_9blok_all.csv` in the same folder as `Script.R`.
2. Set that folder as the working directory in RStudio and run `Script.R`.
3. Run `Graphical_Abstract.R` in the same session.

You need `dplyr` and `ggplot2`. On our computer, reading the CSV took about a minute and a half and used about 6 GB of memory.

The two scripts in `data_preparation` show how we made the CSV. You don't have to run them. They also need `jsonlite`, `curl` and `arrow`.

## Data

The CSV has 12,642,762 games in 20 columns. We replaced the player names with numbers, but the games are not anonymous: the `Site` column has each game's Lichess address, and the page there shows who played. `Script.R` keeps 1,211,965 of these games.

The games come from the [Lichess standard chess games dataset](https://huggingface.co/datasets/Lichess/standard-chess-games/tree/de4e636eddf568a9394cc01fb0b9e1da04a6babf) (revision `de4e636`), which Lichess shares under CC0.
