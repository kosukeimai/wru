
<!-- README.md is generated from README.Rmd. Please edit that file -->

# wru: Who Are You? Bayesian Prediction of Racial Category Using Surname and Geolocation <img src="man/figures/logo.png?raw=TRUE" align="right" height="138" alt="Package logo" />

[![R-CMD-check](https://github.com/kosukeimai/wru/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kosukeimai/wru/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version-last-release/wru)](https://cran.r-project.org/package=wru)
![CRAN downloads](http://cranlogs.r-pkg.org/badges/grand-total/wru)

This R package implements the following methods:

- BISG (see Imai, K. and K. Khanna. (2016). "[Improving Ecological Inference by Predicting Individual Ethnicity from Voter Registration Record](https://imai.fas.harvard.edu/research/race/)." Political Analysis, Vol. 24, No. 2 (Spring), pp. 263-272. [doi: 10.1093/pan/mpw001](https://dx.doi.org/10.1093/pan/mpw001)
- fBISG (see Imai, K., S. Olivella, and E. T.R. Rosenman. (2022). "[Addressing Census data problems in race imputation via fully Bayesian Improved Surname Geocoding and name supplements](https://imai.fas.harvard.edu/research/racepred/)." Science Advances, Vol. 8, No. 49 (December), pp. 1-10. [doi: 10.1126/sciadv.adc9824](https://dx.doi.org/10.1126/sciadv.adc9824)
- eBISG (see Dasanaike, N. and K. Imai. (2026). "[Using Embedding Models to Improve Probabilistic Race Prediction](https://imai.fas.harvard.edu/research/ebisg/)." arXiv preprint. [doi: 10.48550/arXiv.2604.22555](https://doi.org/10.48550/arXiv.2604.22555)
- lBISG (see Chasalow, K., N. Dasanaike, and K. Imai. (2026). "[Probabilistic Race and Ethnicity Prediction Using Group-Specific Name Lists](https://imai.fas.harvard.edu/research/lbisg/)." arXiv preprint. [doi: 10.48550/arXiv.2610.06273](https://doi.org/10.48550/arXiv.2610.06273)

## Installation

You can install the released version of **wru** from
[CRAN](https://cran.r-project.org/package=wru) with:

``` r
install.packages("wru")
```

Or you can install the development version of **wru** from
[GitHub](https://github.com/kosukeimai/wru) with:

``` r
# install.packages("pak")
pak::pkg_install("kosukeimai/wru")
```

## Using wru

Here is a simple example that predicts the race/ethnicity of voters
based only on their surnames.

``` r
library(wru)
future::plan(future::multisession)
predict_race(voter.file = voters, surname.only = TRUE)
```

The above produces the following output, where the last five columns are
probabilistic race/ethnicity predictions (e.g., `pred.his` is the
probability of being Hispanic/Latino):

     VoterID    surname state CD county  tract block age sex party PID place    pred.whi    pred.bla     pred.his    pred.asi    pred.oth
           1     Khanna    NJ 12    021 004000  3001  29   0   Ind   0 74000 0.045110474 0.003067623 0.0068522723 0.860411906 0.084557725
           2       Imai    NJ 12    021 004501  1025  40   0   Dem   1 60900 0.052645440 0.001334812 0.0558160072 0.719376581 0.170827160
           3     Rivera    NY 12    061 004800  6001  33   0   Rep   2 51000 0.043285692 0.008204605 0.9136195794 0.024316883 0.010573240
           4    Fifield    NJ 12    021 004501  1025  27   0   Dem   1 60900 0.895405704 0.001911388 0.0337464844 0.011079323 0.057857101
           5       Zhou    NJ 12    021 004501  1025  28   1   Dem   1 60900 0.006572555 0.001298962 0.0005388581 0.982365594 0.009224032
           6   Ratkovic    NJ 12    021 004000  1025  35   0   Ind   0 60900 0.861236727 0.008212824 0.0095395642 0.011334635 0.109676251
           7    Johnson    NY  9    061 014900  4000  25   0   Dem   1 51000 0.543815322 0.344128607 0.0272403940 0.007405765 0.077409913
           8      Lopez    NJ 12    021 004501  1025  33   0   Rep   2 60900 0.038939877 0.004920643 0.9318797791 0.012154125 0.012105576
           9 Wantchekon    NJ 12    021 004501  1025  50   0   Rep   2 60900 0.330697188 0.194700665 0.4042849478 0.021379541 0.048937658
          10      Morse    DC  0    001 001301  3005  29   1   Rep   2 50000 0.866360147 0.044429853 0.0246568086 0.010219712 0.054333479

### Using geolocation

In order to predict race/ethnicity based on surnames *and* geolocation,
a user needs to provide a valid U.S. Census API key to access the census
statistics. You can request a U.S. Census API key from [the U.S. Census
API key signup page](http://api.census.gov/data/key_signup.html). Once
you have an API key, you can use the package to download relevant Census
geographic data on demand and condition race/ethnicity predictions on
geolocation (county, tract, block, or place).

First, you should save your census key to your `.Rprofile` or
`.Renviron`. Below is an example procedure:

    usethis::edit_r_environ()
    # Edit the file with the following:
    CENSUS_API_KEY=YourKey
    # Save and close the file
    # Restart your R session

The following example predicts the race/ethnicity of voters based on
their surnames, census tract of residence (`census.geo = "tract"`), and
party registration (`party = "PID"`). Note that a valid API key must be
stored in a `CENSUS_API_KEY` environment variable or provided with the
`census.key` argument in order for the function to download the relevant
tract-level data.

``` r
library(wru)
predict_race(voter.file = voters, census.geo = "tract", party = "PID")
```

     VoterID    surname state CD county  tract block age sex party PID place    pred.whi     pred.bla     pred.his   pred.asi    pred.oth
           1     Khanna    NJ 12    021 004000  3001  29   0   Ind   0 74000 0.021711601 0.0009552652 2.826779e-03 0.93364592 0.040860431
           2       Imai    NJ 12    021 004501  1025  40   0   Dem   1 60900 0.015364583 0.0002320815 9.020240e-03 0.90245186 0.072931231
           3     Rivera    NY 12    061 004800  6001  33   0   Rep   2 51000 0.092415538 0.0047099965 7.860806e-01 0.09924761 0.017546300
           4    Fifield    NJ 12    021 004501  1025  27   0   Dem   1 60900 0.854810748 0.0010870744 1.783931e-02 0.04546436 0.080798514
           5       Zhou    NJ 12    021 004501  1025  28   1   Dem   1 60900 0.001548762 0.0001823506 7.031116e-05 0.99501901 0.003179566
           6   Ratkovic    NJ 12    021 004000  1025  35   0   Ind   0 60900 0.852374629 0.0052590592 8.092435e-03 0.02529163 0.108982246
           7    Johnson    NY  9    061 014900  4000  25   0   Dem   1 51000 0.831282563 0.0613242553 1.059715e-02 0.01602557 0.080770461
           8      Lopez    NJ 12    021 004501  1025  33   0   Rep   2 60900 0.062022518 0.0046691402 8.218906e-01 0.08321206 0.028205698
           9 Wantchekon    NJ 12    021 004501  1025  50   0   Rep   2 60900 0.396500218 0.1390722877 2.684107e-01 0.11018413 0.085832686
          10      Morse    DC  0    001 001301  3005  29   1   Rep   2 50000 0.861168219 0.0498449102 1.131154e-02 0.01633532 0.061340015

In `predict_race()`, the `census.geo` options are “county”, “tract”,
“block” and “place”. Here is an example of prediction based on census
statistics collected at the level of “place”:

``` r
predict_race(voter.file = voters, census.geo = "place", party = "PID")
```

     VoterID    surname state CD county  tract block age sex party PID place    pred.whi     pred.bla     pred.his   pred.asi    pred.oth
           1     Khanna    NJ 12    021 004000  3001  29   0   Ind   0 74000 0.042146148 0.0620484276 9.502254e-02 0.55109761 0.249685278
           2       Imai    NJ 12    021 004501  1025  40   0   Dem   1 60900 0.018140322 0.0002204255 1.026018e-02 0.90710894 0.064270133
           3     Rivera    NY 12    061 004800  6001  33   0   Rep   2 51000 0.015528660 0.0092292671 9.266893e-01 0.04182290 0.006729825
           4    Fifield    NJ 12    021 004501  1025  27   0   Dem   1 60900 0.879537890 0.0008997896 1.768379e-02 0.03982601 0.062052518
           5       Zhou    NJ 12    021 004501  1025  28   1   Dem   1 60900 0.001819394 0.0001723242 7.957542e-05 0.99514078 0.002787926
           6   Ratkovic    NJ 12    021 004000  1025  35   0   Ind   0 60900 0.834942701 0.0038157857 4.933723e-03 0.04021245 0.116095337
           7    Johnson    NY  9    061 014900  4000  25   0   Dem   1 51000 0.290386744 0.5761904554 4.112613e-02 0.01895885 0.073337820
           8      Lopez    NJ 12    021 004501  1025  33   0   Rep   2 60900 0.065321588 0.0039558641 8.339387e-01 0.07461133 0.022172551
           9 Wantchekon    NJ 12    021 004501  1025  50   0   Rep   2 60900 0.428723819 0.1209683869 2.796062e-01 0.10142953 0.069272098
          10      Morse    DC  0    001 001301  3005  29   1   Rep   2 50000 0.716211008 0.1899554127 1.867133e-02 0.01025241 0.064909839

### Downloading census data

It is also possible to pre-download Census geographic data, which can
save time when running `predict_race()`. The example dataset `voters`
includes people in DC, NJ, and NY. The following example subsets voters
in DC and NJ, and then uses `get_census_data()` to download census
geographic data in these two states (a valid API key must be stored in a
`CENSUS_API_KEY` environment variable or provided with the `key`
argument). Census data is assigned to an object named `census.dc.nj`.
The `predict_race()` statement predicts the race/ethnicity of voters in
DC and NJ using the pre-downloaded census data
(`census.data = census.dc.nj`). This example conditions race/ethnicity
predictions on voters’ surnames, block of residence
(`census.geo = "block"`), age (`age = TRUE`), and party registration
(`party = "PID"`).

Please note that the input parameters `age` and `sex` must have the same
values in `get_census_data()` and `predict_race()`, i.e., `TRUE` in both
or `FALSE` in both. In this case, predictions are conditioned on age but
not sex, so `age = TRUE` and `sex = FALSE` in both the
`get_census_data()` and `predict_race()` statements.

``` r
library(wru)
voters.dc.nj <- voters[voters$state %in% c("DC", "NJ"), ]
census.dc.nj <- get_census_data(state = c("DC", "NJ"), age = TRUE, sex = FALSE)
predict_race(voter.file = voters.dc.nj, census.geo = "block", census.data = census.dc.nj, age = TRUE, sex = FALSE, party = "PID")
```

This produces the same result as the following statement, which
downloads census data during evaluation rather than using pre-downloaded
data:

``` r
predict_race(voter.file = voters.dc.nj, census.geo = "block", age = TRUE, sex = FALSE, party = "PID")
```

Using pre-downloaded Census data may be useful for the following
reasons:

- You can save a lot of time in future runs of `predict_race()` if the
  relevant census data has already been saved;
- The machines used to run `predict_race()` may not have internet
  access;
- You can obtain timely snapshots of census geographic data that match
  your voter file.

Downloading data using `get_census_data()` may take a long time,
especially in large states or when using small geographic levels. If
block-level census data is not required, downloading census data at the
tract level will save time. Similarly, if tract-level data is not
required, county-level data may be specified in order to save time.

``` r
library(wru)
voters.dc.nj <- voters[voters$state %in% c("DC", "NJ"), ]
census.dc.nj2 <- get_census_data(state = c("DC", "NJ"), age = TRUE, sex = FALSE, census.geo = "tract")  
predict_race(voter.file = voters.dc.nj, census.geo = "tract", census.data = census.dc.nj2, party = "PID", age = TRUE, sex = FALSE)
predict_race(voter.file = voters.dc.nj, census.geo = "county", census.data = census.dc.nj2, age = TRUE, sex = FALSE)  # Pr(Race | Surname, County)
predict_race(voter.file = voters.dc.nj, census.geo = "tract", census.data = census.dc.nj2, age = TRUE, sex = FALSE)  # Pr(Race | Surname, Tract)
predict_race(voter.file = voters.dc.nj, census.geo = "county", census.data = census.dc.nj2, party = "PID", age = TRUE, sex = FALSE)  # Pr(Race | Surname, County, Party)
predict_race(voter.file = voters.dc.nj, census.geo = "tract", census.data = census.dc.nj2, party = "PID", age = TRUE, sex = FALSE)  # Pr(Race | Surname, Tract, Party)
```

#### Interact directly with the Census API

You can use `census_geo_api()` to manually construct a census object.
The example below creates a census object with county-level and
tract-level data in DC and NJ, while avoiding downloading block-level
data. Note that the `state` argument requires a vector of two-letter
state abbreviations.

``` r
census.dc.nj3 = list()

county.dc <- census_geo_api(state = "DC", geo = "county", age = TRUE, sex = FALSE)
tract.dc <- census_geo_api(state = "DC", geo = "tract", age = TRUE, sex = FALSE)
census.dc.nj3[["DC"]] <- list(state = "DC", county = county.dc, tract = tract.dc, age = TRUE, sex = FALSE)

tract.nj <- census_geo_api(state = "NJ", geo = "tract", age = TRUE, sex = FALSE)
county.nj <- census_geo_api(state = "NJ", geo = "county", age = TRUE, sex = FALSE)
census.dc.nj3[["NJ"]] <- list(state = "NJ", county = county.nj, tract = tract.nj, age = TRUE, sex = FALSE)
```

Note: The age and sex parameters must be consistent when creating the
Census object and using that Census object in the predict_race function.
If one of these parameters is TRUE in the Census object, it must also be
TRUE in the predict_race function.

After saving the data in censusObj2 above, we can condition
race/ethnicity predictions on different combinations of input variables,
without having to re-download the relevant Census data.

``` r
predict_race(voter.file = voters.dc.nj, census.geo = "county", census.data = census.dc.nj3, age = TRUE, sex = FALSE)  # Pr(Race | Surname, County)
predict_race(voter.file = voters.dc.nj, census.geo = "tract", census.data = census.dc.nj3, age = TRUE, sex = FALSE)  # Pr(Race | Surname, Tract)
predict_race(voter.file = voters.dc.nj, census.geo = "county", census.data = census.dc.nj3, party = "PID", age = TRUE, sex = FALSE)  # Pr(Race | Surname, County, Party)
predict_race(voter.file = voters.dc.nj, census.geo = "tract", census.data = census.dc.nj3, party = "PID", age = TRUE, sex = FALSE)  # Pr(Race | Surname, Tract, Party)
```

### Parallelization

For larger scale imputations, garbage collection can become a problem
and your machine(s) can quickly run out of memory (RAM). We recommended
using the `future.callr::callr` plan instead of `future::multisession`.
The `callr` plan instantiates a new session at every iteration of your
parallel loop or map. Although this has the negative effect of creating
more overhead, it also clears sticky memory elements that can grow to
eventual system failure when using `multisession`. You end up with a
process that is more stable, but slightly slower.

``` r
library(wru)
future::plan(future.callr::callr)
# ...
```

### Using surname embeddings (eBISG)

Nearly 10% of US voters have surnames that do not appear in the Census
surname list. Standard BISG has no name-specific information for these
voters and instead falls back on a name-independent imputation (the column means
of the matched surname probabilities), which gives every unmatched name
the same prediction. The `eBISG` model fills this gap. `eBISG` embeds each
unmatched surname with a pre-trained sentence-transformer (E5-Large by
default), then runs a small neural network trained on Census 2020 data
to predict race-conditional probabilities for that specific name. For
names that *are* in the Census list, predictions are identical to
standard BISG.

`eBISG` is opt-in. It depends on Python with `sentence-transformers` and
`torch`; the first call additionally downloads about 17 MB of
pre-trained MLP weights from the package’s GitHub release.

Run this once per machine to set up the environment:

``` r
library(wru)
setup_ebisg()
# Installs sentence-transformers + torch into the 'r-ebisg' virtualenv
# and downloads the MLP weight files.
```

Consider a small voter file with one surname that is found in the Census race-name frequency tables (`Smith`),
and two surnames that are not (`Rajasekhar`, a Tamil name, and `Schwarzenegger`, an Austrian-German name):

``` r
demo <- data.frame(
  surname = c("Smith", "Rajasekhar", "Schwarzenegger"),
  state   = "NJ",
  stringsAsFactors = FALSE
)

predict_race(voter.file = demo, surname.only = TRUE, model = "BISG")
```

             surname state    pred.whi    pred.bla    pred.his    pred.asi    pred.oth
    1          Smith    NJ 0.663005990 0.232872914 0.028090777 0.006953018 0.069077301
    2     Rajasekhar    NJ 0.663005990 0.232872914 0.028090777 0.006953018 0.069077301
    3 Schwarzenegger    NJ 0.663005990 0.232872914 0.028090777 0.006953018 0.069077301

Standard BISG cannot distinguish them, and the two unmatched surnames receive the *same* prediction. With eBISG:

``` r
predict_race(voter.file = demo, surname.only = TRUE, model = "eBISG")
```

             surname state    pred.whi    pred.bla    pred.his    pred.asi    pred.oth
    1          Smith    NJ 0.663005990 0.232872914 0.028090777 0.006953018 0.069077301
    2     Rajasekhar    NJ 0.528512168 0.020206366 0.032476816 0.411517171 0.007287581
    3 Schwarzenegger    NJ 0.987577004 0.004130978 0.005649397 0.000511518 0.002131135

`Smith` (matched) is left unchanged. `Rajasekhar` is more equally divided between White (~53%) and
 Asian (~41%), and `Schwarzenegger` strongly favors White (~99%). These probabilities reflect
the name-specific signal recovered by the embedding model.

Like standard BISG, eBISG can also use the census race shares of each person's location:

``` r
predict_race(voter.file = voters, census.geo = "tract", model = "eBISG")
```

To use a different sentence-transformer (for example, one of the newer
top entries on the [MTEB
leaderboard](https://huggingface.co/spaces/mteb/leaderboard)), pass a
list to `ebisg.model` with the HuggingFace model ID and a path to a
matching MLP checkpoint trained against that encoder:

``` r
predict_race(
  voter.file = voters, surname.only = TRUE, model = "eBISG",
  ebisg.model = list(
    transformer  = "your-org/your-encoder",
    dim          = 768L,
    surname_mlp  = "/path/to/your-surname-mlp.pt"
  )
)
```

For methodological details on `eBISG`, see Dasanaike, N. and Imai, K.
(2026). "[Using Embedding Models to Improve Probabilistic Race
Prediction](https://arxiv.org/abs/2604.22555)" (arXiv:2604.22555).

### Using name lists (lBISG)

Standard BISG and eBISG both require name-by-race frequency tables obtained from the Census. Such tables do not exist for most groups of interest, such as sub-groups within Census racial categories (for example, Chinese and Japanese within Asian), religious and other ethnic groups, or groups outside the US. The `lBISG` model (list-powered BISG) requires no such table for ethnic inferences, nor even the known geographic distribution of the ethnic group. Instead, `lBISG` takes a short, approximate **name list** for each group, such as can be generated by a language model. A few hundred names per group are usually sufficient, and the lists do not need to be complete, perfectly accurate, or (in most cases) mutually exclusive.

`lBISG` embeds each name with a pre-trained sentence-transformer (E5-Large by default) and trains a model for each list that predicts whether a name is on it. These list scores are estimated out of fold, and the number of training epochs is chosen by cross-validation. The scores are then grouped into K clusters, and the probability of each cluster within each group is recovered from how cluster membership and group membership co-vary across geographic units. These are then combined with the geographic distribution of each group, either where known (e.g., racial groups from the Census) or where recovered from list hit-rates per geographic unit. The number of clusters K is chosen by a held-out criterion, Q(K), that measures how much geography improves the prediction of clusters in held-out geographic units.

`lBISG` is opt-in. It depends on Python with `sentence-transformers` and `torch` (shared with eBISG), plus `scikit-learn` and `scipy`. Because the list models are trained from the lists provided at prediction time, no weights are downloaded. The trained list models can also be saved and reused (see below).

Run this once per machine to set up the environment:

``` r
library(wru)
setup_lbisg()
# Installs sentence-transformers, torch, scikit-learn and scipy into the
# 'r-ebisg' virtualenv.
```

The list scores are clustered with e-means, a mini-batch k-means that is much faster on a GPU and better separates clusters of rare names, when it is installed, and otherwise with scikit-learn's mini-batch k-means on the CPU (`lbisg_control(cluster.method = "auto")`, the default; `"emeans"`, `"minibatch"` and `"faiss"`, exact k-means in faiss, fix the method). Approximate running times for each option, from a national voter file to small files, are in [inst/LBISG_TIMINGS.md](inst/LBISG_TIMINGS.md). e-means requires faiss and the faiss source code, because it is not yet in the released faiss packages:

``` r
setup_lbisg(cluster.method = "emeans", gpu = TRUE)  # also installs faiss
# then, in a shell: git clone https://github.com/facebookresearch/faiss
Sys.setenv(WRU_EMEANS_PATH = "/path/to/faiss/contrib")
fit <- lbisg(..., control = lbisg_control(cluster.method = "emeans"))
```

For Census racial groups, supply `lists` as a named list with dictionary keys `whi`, `bla`, `his` and `asi`. When any of these are missing a list, they receive one constructed from the Census name table (the names that are most distinctive of that group). `oth` may have its own list or be left as the residual group:

``` r
lists <- list(
  whi = c("SCHAEFER", "OLSON", "MCCARTHY", ...),       # a few hundred surnames per group
  bla = c("WASHINGTON", "JEFFERSON", "BOOKER", ...),
  his = c("CASTRO", "GARCIA", "HERNANDEZ", ...),
  asi = c("NGUYEN", "KIM", "RAHMAN", ...)
)

out <- predict_race(voter.file = voter_file, census.geo = "block", model = "lBISG", lists = lists)
```

Unlike BISG, lBISG has no prebuilt name table. Instead, the algorithm trains the list models and then uses them to help define clusters. It then estimates the cluster probabilities (i.e., Pr(cluster | group)) from the supplied set of individuals by solving a system of equations based on geographic variation in group prevalence and its correlation with geographic variation in cluster prevalence across geographies. lBISG therefore requires data on individuals located in various geographies, with the number of geographies ideally much larger than the number of groups. Hence, to predict for only a few people, they must be included in a larger file for their area.

The output below is from a simulated file of 20,000 people over 300 New Jersey census blocks, with lists of 300 surnames per group. Every person's probabilities are estimated from the cluster of their name and the racial geography of their block; list membership matters only through the list scores, which in turn decide the clusters. The first four people have a surname on the white, Black, Hispanic and Asian list, respectively. The last two have surnames that are not on any list, but they still receive informative probabilities because their name embeddings fall into clusters that do have names on the lists:

```
    surname block pred.whi pred.bla pred.his pred.asi pred.oth
   SCHAEFER  2000    0.900    0.001    0.000    0.019    0.080
 WASHINGTON  1008    0.355    0.517    0.123    0.005    0.000
     CASTRO  4006    0.096    0.039    0.864    0.001    0.000
     RAHMAN  1012    0.639    0.000    0.025    0.336    0.000
      BACON  2003    0.089    0.885    0.005    0.000    0.021
     RIDDLE  1005    0.603    0.178    0.126    0.029    0.063
```

The selected number of clusters and the Q(K) curve are returned with the predictions:

``` r
attr(out, "lbisg")$K
#> surname
#>      75
head(attr(out, "lbisg")$Q$surname)
#>    K         Q
#> 1 10 0.1041537
#> 2 15 0.1069087
#> 3 20 0.1092462
#> 4 30 0.1101429
#> 5 50 0.1087609
#> 6 75 0.1105650
```

#### Subgroups of a Census category

One key use of `lBISG` in the US is to divide a Census category into subgroups for which the Census does not publish any names or geographic shares. We illustrate this with Chinese and Japanese within Asian. Instead of providing a single name list for the Asian category, one can supply a separate list for each subgroup, grouped under the category as in the example below. Its Census share in each geographic unit is then divided among the subgroups using the rates at which people there have a name on each subgroup list:

``` r
lists <- list(
  asi = list(
    chinese     = c("ZHANG", "WANG", "CHEN", ...),
    japanese    = c("TANAKA", "SATO", "IMAI", ...),
    other_asian = c("PARK", "NGUYEN", "PATEL", ...)    # everyone else in the category
  )
)

out <- predict_race(voter.file = voter_file, census.geo = "tract", model = "lBISG",
                    lists = lists, control = lbisg_control(exhaustive = TRUE))
```

The output has the usual `pred.whi` to `pred.oth` columns, where `pred.asi` is the sum of its subgroups, plus `pred.chinese`, `pred.japanese` and `pred.other_asian`.

Dividing a category this way assumes that the subgroups with lists span the whole category. If only Chinese and Japanese lists were provided, every predicted Asian person would be split between those two groups, regardless of how many Korean, Vietnamese, Indian, or other Asian ethnic groups were found in the area. `lBISG` therefore refuses to divide a category until it is stated that the subgroups are completely defined with `lbisg_control(exhaustive = TRUE)`. Without it, the function stops with an error explaining this assumption. Before setting `exhaustive = TRUE`, it is recommended that one includes a residual list for everyone else in the category, like `other_asian` above. The names provided on this residual list should be typical of the broader (e.g., Asian) category that are on none of the subgroup lists, and should not contain names found on the explicitly defined subgroup lists.

#### First names (lBIFSG)

As with BIFSG, first names can be added to surnames. lBIFSG applies lBISG separately to each name field, with its own list models, clusters and number of clusters K, and combines the two posteriors as P(race | first-name cluster, geography) times P(race | surname cluster, geography), divided by the geographic prior and normalized. This assumes that the first-name and surname clusters are independent given race and geography. A first-name list can be passed for each group alongside the surname lists.

``` r
predict_race(voter.file = voter_file, census.geo = "block", model = "lBISG",
             names.to.use = "surname, first",
             lists = list(surname = lists, first = first_name_lists))
```

Settings such as the candidate values of K or the maximum number of training epochs are passed through `control`:

``` r
predict_race(voter.file = voter_file, census.geo = "block", model = "lBISG", lists = lists,
             control = lbisg_control(max.epochs = 50, K.grid = c(10, 20, 50, 100, 200)))
```

#### Specifying or learning geographic prevalence

Like BISG, lBISG needs the share of each group in each geographic unit (the geographic prior). These can either be passed directly where known, or inferred from the lists where unknown.

**US Census race categories.** `predict_race()` uses the shares from the Census at `census.geo`, as in the examples above.

**Own shares for every group.** More generally, where geographic shares are known, they can be passed to `lbisg()` as `prior`, with one row per person and one column per group. Each row must sum to 1, so the columns must cover everyone, including a residual group if needed. For example, with estimates of the Japanese share of each tract, `prior` would hold a column for Japanese and columns for every other group, each with a list except at most one residual group:

``` r
fit <- lbisg(names = df$surname, geo = df$tract, lists = my_lists, prior = tract_shares)
```

**Shares for coarse groups only.** Where geography is known for coarse groups but not subgroups (e.g., the geographic distribution of Asians is known, but not that of Chinese or Japanese), the subgroup shares can be recovered from the lists. With `predict_race()`, use the nested `lists` syntax shown in the subgroups section above. With `lbisg()`, pass the coarse shares as `coarse.prior` and the coarse group of each list as `coarse.map`. Each row of `coarse.prior` must also sum to 1, so every coarse group needs a column; one coarse group (here `other`) may be left without a list and keeps its coarse share:

``` r
fit <- lbisg(
  names = df$surname, geo = df$county,
  lists = list(chinese = chinese_list, japanese = japanese_list, other_asian = other_asian_list,
               white = white_list, black = black_list, hispanic = hispanic_list),
  coarse.prior = df[, c("asian", "white", "black", "hispanic", "other")],
  coarse.map = c(chinese = "asian", japanese = "asian", other_asian = "asian",
                 white = "white", black = "black", hispanic = "hispanic"),
  control = lbisg_control(exhaustive = TRUE)
)
head(fit$posterior)
```

**No shares at all.** Where no geographic distribution is known for any group, either coarse groups or subgroups, leave out both `prior` and `coarse.prior`, and the shares can be recovered from list hit-rates alone. The lists must then cover every group, which is again stated with `exhaustive = TRUE`.

``` r
fit <- lbisg(
  names = df$surname, geo = df$district,
  lists = list(group_a = list_a, group_b = list_b, group_c = list_c,
               other = other_list),     # together, the lists cover everyone
  control = lbisg_control(exhaustive = TRUE)
)
head(fit$prior)       # recovered share of each group in each person's district
fit$recovered         # estimated coverage of each list
```

`lbisg_recover_prevalence()` returns the recovered shares on their own.

#### Checking list quality

When the geographic prior is known, `lbisg_list_quality()` estimates how well each list separates the groups without any group labels. For the simulated file above:

``` r
q <- lbisg_list_quality(df$surname, df$block, lists, prior = block_shares)
lapply(q, round, 3)
#> $Pi                      # P(name on list | group); rows are groups, columns lists
#>       whi   bla   his   asi
#> whi 0.046 0.008 0.018 0.000
#> bla 0.001 0.066 0.016 0.009
#> his 0.004 0.000 0.478 0.000
#> asi 0.000 0.004 0.012 0.416
#> oth 0.000 0.000 0.000 0.000
#> $D                       # diagonal dominance: 1 for perfect lists
#> [1] 0.245
#> $coverage
#>   whi   bla   his   asi
#> 0.046 0.066 0.478 0.416
#> $precision
#>   whi   bla   his   asi
#> 0.946 0.748 0.904 0.968
```

#### Applications outside the US

Nothing in `lbisg()` is specific to the US. The groups, geographic units, and geographic prior can all come from another country setting, and the names can be listed in any script that the embedding model is able to handle. For example, to predict religious sect from surnames and localities in a voter registry, supply a list for each sect and, optionally, the share of each sect in each locality, and use a multilingual embedding model:

``` r
fit <- lbisg(
  names = df$surname, geo = df$locality,
  lists = list(maronite = maronite_list, sunni = sunni_list, shia = shia_list,
               druze = druze_list, orthodox = orthodox_list, catholic = catholic_list),
  prior = locality_shares,      # one row per person, one column per sect
  control = lbisg_control(embedding.model = "intfloat/multilingual-e5-large")
)
```

Here, `locality_shares` has one row per person, giving the share of each sect in that person's locality, and each row sums to 1 (illustrative values):

``` r
head(locality_shares, 3)
#>   maronite sunni shia druze orthodox catholic
#> 1     0.62  0.05 0.02  0.00     0.21     0.10
#> 2     0.62  0.05 0.02  0.00     0.21     0.10
#> 3     0.01  0.55 0.40  0.00     0.03     0.01
```

As in the US, it is also possible to supply only a `coarse.prior` table together with a `coarse.map` argument specifying which sects belong to which coarse groups.

Any sentence-transformer on HuggingFace can be passed as `embedding.model`. When the geographic shares of the groups are unknown, leave out `prior` and the shares are recovered from the lists, which must then cover every group (`exhaustive = TRUE`). The paper applies lBISG to the Lebanese voter registry in this way.

#### Saving and reusing list models

The list models trained in a run can be saved and reused in later runs, which then skip the training of the list models. To save them, set `save.models` in `lbisg_control()` to the path of a file. After the run, the list models of each name field are fit to all the distinct names and saved together in that file, and its directory is created if it does not exist:

``` r
fit <- lbisg(names = df$surname, geo = df$tract, lists = surname_lists, prior = tract_shares,
             first.names = df$first, first.lists = first_lists,
             control = lbisg_control(save.models = "models/my_models.pt"))
```

In a later run, pass the same path to `pretrained`. The lists are then not needed:

``` r
fit2 <- lbisg(names = df2$surname, geo = df2$tract, prior = tract_shares2,
              first.names = df2$first, pretrained = "models/my_models.pt")
```

The names and the geographic prior are still required, since the clusters and the probability of each cluster within each group are estimated from the individuals in `df2`. The groups in `prior` do not need to match the lists used to train the models, because the models are only used to define the clusters. `pretrained` cannot be used without `prior`, since recovering the geographic prevalence of each group requires the lists themselves.

For methodological details on `lBISG`, see Chasalow, K., Dasanaike, N. and Imai, K. (2026). "[Probabilistic Race and Ethnicity Prediction Using Group-Specific Name Lists](https://arxiv.org/abs/2610.06273)" (arXiv:2610.06273).

## Census Data

This package uses the Census Bureau Data API but is not endorsed or
certified by the Census Bureau.

U.S. Census Bureau (2021, October 8). Decennial Census API. Census.gov.
Retrieved from
<https://www.census.gov/data/developers/data-sets/decennial-census.html>

## A related song

[![Thumbnail of the music video for “Who Are You” by The
Who](https://img.youtube.com/vi/PNbBDrceCy8/maxresdefault.jpg)](https://www.youtube.com/watch?v=PNbBDrceCy8)
