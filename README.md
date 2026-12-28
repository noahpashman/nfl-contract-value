# NFL Contract Value Analyzer

Built by Noah Pashman · [Try the live app](https://noahpashman.shinyapps.io/nfl-contract-value/)

![NFL Contract Value Analyzer app](images/app_preview.jpg)

I built this to answer a simple question. Given what a player had done before he signed, did his team pay him the right amount?

The model looks at every NFL contract signed since 2013 and estimates what players with similar production, age, availability and contract length usually get paid. Then it compares that to what the player actually got. Think of it like a Zestimate for NFL contracts.

Every contract gets four grades.

* **Price grade.** Was the deal fairly priced the day he signed it?
* **Guarantee grade.** Was the guaranteed money in line with the market?
* **Realized grade.** Looking back, did he earn it with how he actually played?
* **Current value.** If he signed the same deal today, what would his most recent full season be worth?

Every number comes with a range of comparable deals instead of one single number, and all money is shown in 2026 cap dollars so a 2015 contract and a 2026 contract can be compared directly.

## How to read a grade

Here is Jalen Hurts as an example.

> 2023 extension, 5 years, $68M per year. Market value $67.4M. Half of comparable deals land between $45M and $101M. Grade: Fair.

* **Market value** is the median of what comparable deals pay. On contracts the model never saw, 48.6% came in above it, so it really is the middle.
* **The 25th to 75th percentile range** is where half of comparable deals land. On held out contracts it caught 49.7%.
* **Bargain or Overpaid** only shows up when a deal is way off, beyond where about two thirds of comparable deals land and at least about $1.5M a year apart. Most deals grade Fair, which is how it should be.
* **Rookie deals and minimum salary deals** don't get a price grade because their pay is set by draft slot or the league minimum, not negotiated. The app says that instead of leaving it blank.

## How accurate it is

I didn't want to grade the model on contracts it had already learned from, so I tested it the hard way. I trained it only on older contracts and had it predict newer ones it had never seen, across five different time periods from 2017 through 2026. That's 2,294 test contracts in total.

| Position | R² | Typical miss | Average miss | Confidence |
|---|---|---|---|---|
| RB | 0.78 | 20% | $1.9M | High |
| QB | 0.77 | 36% | $7.5M | High |
| WR | 0.76 | 30% | $3.8M | High |
| ED | 0.74 | 28% | $3.7M | High |
| CB | 0.71 | 24% | $2.9M | High |
| TE | 0.67 | 20% | $2.1M | High |
| IDL | 0.65 | 27% | $3.3M | High |
| S | 0.65 | 26% | $2.6M | High |
| LB | 0.64 | 26% | $2.7M | High |
| OT | 0.60 | 29% | $4.8M | Medium |
| IOL | 0.52 | 26% | $3.2M | Medium |

Overall it explains about 75% of the differences in pay with a typical miss of about 27%, and it held up in every test period. I chose a regression on purpose so every number it gives can be explained.

Full numbers are in `output/model_validation.csv` and `output/backtest_by_period.csv`.

## How it works

There is a separate model for each of 11 position groups, because the market pays a quarterback very differently than a guard. Each one is a regression that uses production from the last season and the season before, age, games played, contract length, and whether the deal was an extension or a free agent signing.

The production stats depend on the position. Receivers use yards per game, quarterbacks use EPA per dropback, pass rushers use sacks plus QB hits, corners use passes defended and yards allowed per target, and linemen use snap share.

A few decisions that made the biggest difference

* **Only negotiated deals teach the model.** Rookie deals, franchise tags and RFA tenders are set by formula, so they get graded but the model doesn't learn from them.
* **Pay is measured as a share of the salary cap.** The cap went from $121M in 2012 to $300M in 2026, so raw dollars aren't comparable.
* **Pay is modeled on a log scale.** Going from 90 to 100 yards per game is worth way more than going from 30 to 40. My first version used a straight line and called every star receiver overpaid.
* **Contract length matters a lot.** A one year prove it deal and a five year deal get priced very differently. Adding it improved every position.
* **Deals under 1% of the cap are left out of training.** Those salaries sit near the league minimum no matter how the player played.
* **Players with weak stats are handled in two steps.** First the model asks how likely it is that his stats would get him a real contract at all. Then it asks how much that contract would be. Without this, a receiver with 5 yards per game was valued around $4M.
* **I checked the statistics.** None of the inputs overlap too much with each other, so there's no multicollinearity (every VIF is under 3.6). The misses were bigger for some players than others, which is heteroscedasticity, so I used weighted regression to even that out. That fixed it at 10 of 11 positions. QB was the one exception, so I used robust standard errors there, which make the significance tests hold up anyway.
* **Advanced stats were only kept where they helped.** I tested PFR advanced stats at every position. They improved corners and interior defensive linemen, so I kept them there and dropped them everywhere else.

## What I found

**Teams pay a premium to extend players.** With the same production, age and contract length, an extension costs about 20% more than a free agent deal at WR, 25% at RB, around 30% at most defensive positions, and close to 40% at CB. That showed up at 10 of 11 positions. Part of it is teams paying to keep a player off the open market, and part of it is that teams extend the players they believe in most.

**Longer deals carry a higher yearly salary.** Doubling the length of a contract adds about a third to the yearly salary at the skill positions and even more on the offensive line, where only proven starters get long deals.

## What it can't do

* Box scores can't measure blocking, so offensive line grades are the least reliable. Trent Williams grades as overpaid at signing because snap share can't tell he was an All Pro.
* QB has the widest ranges. There aren't many QB contracts, and the top of that market moves fast.
* It can't see cap space, team need, injuries, film or how hard an agent pushes.
* Realized value only counts seasons where a player played at least 4 games, so it goes easy on busts who barely played.
* 2026 is a partial season, scaled up to a 17 game pace.
* Kickers, punters, long snappers and fullbacks aren't modeled because their pay barely changes with performance.

## Files

| File | What it does |
|---|---|
| `01_pull_data.R` | Downloads contracts, stats, snap counts and PFR advanced stats |
| `features.R` | Builds the inputs and holds the model formulas |
| `03_market_models.R` | Tests the models on past contracts and fits the final versions |
| `04_grade_contracts.R` | Grades every contract |
| `app.R` | The Shiny app |
| `02_wr_market_model.R` | My first WR prototype, kept to show where it started |
| `output/` | Accuracy results, model coefficients and grades for every 2026 contract |
| `data/` | Salary cap by year and team colors |

## Run it yourself

```r
install.packages(c("tidyverse", "car", "lmtest", "sandwich", "shiny", "bslib", "DT"))
source("01_pull_data.R")
source("03_market_models.R")
source("04_grade_contracts.R")
shiny::runApp("app.R")
```

It takes about a minute. The full grades file and raw data are rebuilt by the scripts, so they aren't stored here.

Data comes from OverTheCap and nflverse. This is an independent project and isn't affiliated with or endorsed by the NFL.
