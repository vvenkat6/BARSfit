# Run from the project root with Rscript tools/preflight.R
# This runs against the source tree without first installing the package.
stopifnot(file.exists("DESCRIPTION"),file.exists("R/reference.R"))
message("Checking BARSfit ",read.dcf("DESCRIPTION",fields="Version")[1L,1L],
        " with ",R.version.string)
for (path in list.files("R", pattern="[.]R$",full.names=TRUE)) source(path)
for (path in c(list.files("tests",pattern="[.]R$",full.names=TRUE),
               "inst/examples/eight.R")) {
  message("Checking ", path)
  code <- readLines(path, warn=FALSE)
  eval(parse(text=code[code!="library(BARSfit)"]), envir=new.env(parent=.GlobalEnv))
}
cat("Source tests and example finished. Run R CMD check on the built source as well.\n")
