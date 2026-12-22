# Knit vignettes/articles/flow-table.Rmd.orig to flow-table.Rmd with its
# output and figures, so the site build renders the article without running it.
# The article downloads a 360 MB NHD geodatabase in each of its R and Python
# tabs.
#
#   pixi run -e docs Rscript dev/prerender_flow_table.R
#
# Commit flow-table.Rmd and the flow-table-*.png files it writes.

old <- setwd("vignettes/articles")

knitr::knit("flow-table.Rmd.orig", "flow-table.Rmd")

setwd(old)
