# Manuscript figures

Run the scripts from the repository root. For example, `source("scripts/figure_02.R")` reads the numbered inputs in [data/scripts](../data/scripts/) and writes `figures/figure_02.png`.

Plotting requires ggplot2, dplyr, tidyr, patchwork, ggh4x, ggtext, and scales. Manual artwork and the schematics (Figs. 1 and 10) remain separate.

Optional calculations use **acousticTS 2.1.0** in R and **AcousticScattering.jl 0.1.2** with Julia 1.12.1 for the BEM. New predictions have separate filenames in [data/scripts](../data/scripts/).
