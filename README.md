
# plotpitcherr

plotpitcherr is for college baseball analysts who want to make simple
pitching plots to show coaches and players. It cleans up the pitch
labels TrackMan gives you, draws the strike zone, the pitch mix,
movement and release, and hands back the rate numbers people ask for:
whiff, CSW, chase, hard hit. Pitch colors are fixed, so a four seam
fastball is the same red in every report.

The package expects raw TrackMan data, so there is no setup step.

## Install

``` r
remotes::install_github("tsobazy/plotpitcherr-r")
```

## Use

Everything below runs on `d`, one made-up outing of 100 pitches from a
right handed starter. Read yours in with `d <- read.csv("yourgame.csv")`
and it all works the same.

``` r
library(plotpitcherr)
library(ggplot2)
```

TrackMan tags come in spelled inconsistently, so `clean_pitch()`
standardizes them. Four-Seam, FourSeamFastBall and 4SM all come back as
`fastball`, and anything it does not recognize becomes `other` instead
of disappearing.

``` r
d$pitch <- clean_pitch(d$TaggedPitchType)
table(d$pitch)
#> 
#>  fastball    sinker    cutter    slider   sweeper curveball  changeup  splitter 
#>        48         0        10         0         0        18        24         0 
#>     other 
#>         0
```

`plot_arsenal()` displays a pitcher’s pitch type usage, split by vs. LHH
and vs. RHH.

``` r
plot_arsenal(d)
```

<img src="man/figures/README-arsenal-1.png" alt="" width="100%" />

`plot_strikezone()` plots pitch locations from the catcher’s view, with
the rulebook zone and home plate drawn in. `density = TRUE` draws a 2-D
density surface instead of points.

``` r
plot_strikezone(d, colour = pitch)
```

<img src="man/figures/README-strikezone-1.png" alt="" width="100%" />

`plot_movement()` plots horizontal against induced vertical break, with
a filled marker at each pitch type’s mean. `plot_release()` is the same
plot for release side and height.

``` r
plot_movement(d)
```

<img src="man/figures/README-movement-1.png" alt="" width="100%" />

The rate functions take the raw columns and return one number.

``` r
whiff_pct(d$PitchCall)
#> [1] 0.1860465
csw_pct(d$PitchCall)
#> [1] 0.33
chase_pct(d$PlateLocSide, d$PlateLocHeight, d$PitchCall)
#> [1] 0.3469388
```

`add_pitch_flags()` adds a logical column per pitch instead, so rates
can be computed by any grouping.

``` r
d <- add_pitch_flags(d)
aggregate(cbind(is_whiff, is_swing) ~ pitch, d, mean)
#>       pitch   is_whiff  is_swing
#> 1  fastball 0.04166667 0.4583333
#> 2    cutter 0.00000000 0.3000000
#> 3 curveball 0.16666667 0.4444444
#> 4  changeup 0.12500000 0.4166667
```

The `plot_*()` functions apply `scale_color_pitch()` and `theme_pitch()`
themselves. Add them to any other ggplot to match.

``` r
ggplot(d, aes(RelSpeed, colour = pitch)) +
  geom_density(linewidth = 0.8) +
  scale_color_pitch() +
  labs(title = "Velocity by pitch", x = "Release Speed (mph)", y = NULL) +
  theme_pitch()
```

<img src="man/figures/README-velo-1.png" alt="" width="100%" />

See `vignette("plotpitcherr")` for the full walkthrough.

## What’s in it

|  |  |
|----|----|
| Plots | `plot_arsenal()` `plot_strikezone()` `plot_movement()` `plot_release()` |
| Scales | `scale_color_pitch()` `scale_fill_pitch()` `theme_pitch()` |
| Cleaning | `clean_pitch()` `add_pitch_flags()` |
| Rates | `whiff_pct()` `csw_pct()` `strike_pct()` `chase_pct()` `hard_hit_pct()` `barrel_pct()` `gb_pct()` |
| Predicates | `is_swing()` `is_barrel()` |
| Constants | `pitch_colors` `pitch_aliases` `sz_bounds` `sz_bounds_called` `home_plate` `swing_calls` `strike_calls` `fcsw_calls` `bip_types` |

## Development

``` r
devtools::load_all()
devtools::test()
devtools::check()
devtools::build_readme()
```
