files <- c(list.files("R",pattern="\\.R$",full.names=TRUE),
  list.files(".",pattern="\\.R$",full.names=TRUE))
for (file in files) parse(file)
source("tests/test_prior.R")
source("tests/test_backend.R")
source("tests/test_resume.R")
cat("All bounded numerical and restart tests passed. No production simulation run.\n")
