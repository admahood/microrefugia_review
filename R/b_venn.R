# venn diagram
.libPaths(c("/scratch/project_2016646/r_pkgs/", .libPaths()))
libpath <- .libPaths()[1]

# remotes::install_github('gaospecial/ggVennDiagram')

library(tidyverse)
library(ggVennDiagram)
library(janitor)
library(ggpubr)


# using non-strict coding ======================================================
d <- readr::read_csv('data/cleaned_and_merged_data___preliminary.csv')


n_mr <- d |> filter(main_concept == 'microrefugia', 
                    is_the_specified_refugia_defined == 'no') |>
  pull(article_id) |>
  unique() |>
  length()
t_mr <- d |> filter(main_concept == 'microrefugia') |>
  pull(article_id) |>
  unique() |>
  length()

n_cr <- d |> filter(main_concept == 'climate_refugia') |>
  pull(article_id) |>
  unique() |>
  length()

xm <- list(
  space = d |>
    dplyr::filter(space_indef == 'yes', main_concept == 'microrefugia') |>
    dplyr::pull(article_id),
  time = d |>
    dplyr::filter(time_indef == 'yes', main_concept == 'microrefugia') |>
    dplyr::pull(article_id),
  climate= d |>
    dplyr::filter(climate_indef == 'yes', main_concept == 'microrefugia') |>
    dplyr::pull(article_id),
  biology = d |>
    dplyr::filter(biological_indef == "yes", main_concept == 'microrefugia') |>
    dplyr::pull(article_id)
)

xc <- list(
  space = d |>
    dplyr::filter(space_indef == 'yes', main_concept == 'climate_refugia') |>
    dplyr::pull(article_id),
  time = d |>
    dplyr::filter(time_indef == 'yes', main_concept == 'climate_refugia') |>
    dplyr::pull(article_id),
  climate= d |>
    dplyr::filter(climate_indef == 'yes', main_concept == 'climate_refugia') |>
    dplyr::pull(article_id),
  biology = d |>
    dplyr::filter(biological_indef == "yes", main_concept == 'climate_refugia') |>
    dplyr::pull(article_id)
)

p_venn <- ggVennDiagram(xm, label_color = 'black', label_font = 'bold') +
  scale_fill_gradient(low="grey97",high = "springgreen", guide = 'none') +
  ggtitle(paste0("Microrefugia (n = ", t_mr, ', ',n_mr, ' Undefined)'))

# strict coding ================================================================

dd <- readr::read_csv('data/definition_strict.csv')

undefined <- dd |> filter(is_the_specified_refugia_defined == 'no') |>
  pull(article_id) |>
  unique() |>
  length()
defined <- dd |> filter(is_the_specified_refugia_defined == 'yes') |>
  pull(article_id) |>
  unique() |>
  length()


# strict
xms <- list(
  space = dd |>
    dplyr::filter(space_micro %in% c('yes')) |>
    dplyr::pull(article_id),
  time = dd |>
    dplyr::filter(time_micro %in% c('yes')) |>
    dplyr::pull(article_id),
  climate= dd |>
    dplyr::filter(climate_micro %in% c('buffered', 'decoupled'#, 'climate_only'
                                       )) |>
    dplyr::pull(article_id),
  biology = dd |>
    dplyr::filter(biology_micro %in% c('yes')) |>
    dplyr::pull(article_id)
)

# with partials
xmp <- list(
  space = dd |>
    dplyr::filter(space_micro %in% c('yes', 'partial')) |>
    dplyr::pull(article_id),
  time = dd |>
    dplyr::filter(time_micro %in% c('yes', 'partial')) |>
    dplyr::pull(article_id),
  climate= dd |>
    dplyr::filter(climate_micro %in% c('buffered', 'decoupled', 'climate_only'
    )) |>
    dplyr::pull(article_id),
  biology = dd |>
    dplyr::filter(biology_micro %in% c('yes', 'partial')) |>
    dplyr::pull(article_id)
)

p_venn_s <- ggVennDiagram(xms, label_color = 'black', label_font = 'bold') +
  scale_fill_gradient(low="grey97",high = "springgreen", guide = 'none') +
  ggtitle(paste0("Microrefugia: strict definitions (n = ", defined, ', ',undefined, ' Undefined)'))

p_venn_p <- ggVennDiagram(xmp, label_color = 'black', label_font = 'bold') +
  scale_fill_gradient(low="grey97",high = "springgreen", guide = 'none') +
  ggtitle(paste0("Microrefugia: partial defnintions"))

ggpubr::ggarrange(p_venn_s, p_venn_p, nrow = 1, ncol = 2) |>
  ggsave(filename = 'venn_2pan.png', width = 12, height = 6, bg = 'white')
