# Read-only: load required namespaces in the same R installation as PBS.
a <- commandArgs(TRUE); stopifnot(length(a)==1L, a %in% c("gmd","matrix16"))
p <- c("gdxrrw","dplyr","tidyr","readr","ggplot2","Amelia","stringr","purrr","ncdf4",
       "terra","sf","rnaturalearth","rnaturalearthdata","tibble","maps","scales",
       "inline","RcppArmadillo","fields","ggrepel","cowplot","patchwork")
for (pkg in p) if (!requireNamespace(pkg, quietly=TRUE)) stop("Missing R package: ",pkg)
gams <- Sys.getenv("GAMS_DIR"); stopifnot(dir.exists(gams),file.exists(file.path(gams,"gams")),capabilities("cairo"))
gdxrrw::igdx(gams)
cat("R/GAMS/PNG dependencies available.\n")
