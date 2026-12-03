#!/bin/env Rscript
library(wesanderson)

pal = wes_palette('Darjeeling1')
pal[c(2,4)] = pal[c(4,2)]
pal[2] = '#E8B7BE' # pale pink
pal[2] = '#D98A9B' # pink




