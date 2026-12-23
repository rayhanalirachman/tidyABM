#!/bin/bash
# Every model in every framework, one process at a time: results.csv, then results.md.
cd "$(dirname "$0")"
PY="${PY:-python3}"  # a Python with mesa 3.5
{
  echo "model,size,framework,ms"
  for m in wolfsheep flocking schelling wealth deffuant sir mark0 rebellion ising fire voter pd sugarscape; do
    julia --project=. $m/agents.jl
    julia --project=. $m/ark.jl
    "$PY" $m/mesa_model.py
    Rscript $m/tidyabm.R
  done
} | tee results.csv
Rscript - <<'R'
r <- read.csv("results.csv")
r$ratio <- r$ms / r$ms[match(paste(r$model, r$size, "Agents.jl"), paste(r$model, r$size, r$framework))]
cell <- sprintf("%.2f (%.3g ms)", r$ratio, r$ms)
w <- tapply(cell, list(paste(r$model, r$size), r$framework), identity)
w <- w[unique(paste(r$model, r$size)), unique(r$framework), drop = FALSE]
md <- c(paste0("Run ", format(Sys.time(), "%Y-%m-%d %H:%M"), ", ", Sys.info()[["machine"]],
               ". Time relative to Agents.jl (median ms); lower is faster."), "",
        paste("|", paste(c("Model", colnames(w)), collapse = " | "), "|"),
        paste0("|", strrep("---|", ncol(w) + 1)),
        sprintf("| %s | %s |", rownames(w), apply(w, 1, paste, collapse = " | ")))
writeLines(md, "results.md")
writeLines(md)
R
