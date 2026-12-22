# In RStudio, open BARSfit.Rproj first. Run this file one section at a time.
# To try the source tree without installation, load its functions.
for (f in list.files("R", pattern="[.]R$", full.names=TRUE)) source(f)

# 1. Known synthetic answer. No private data are needed.
d <- bars_example()
print(head(d))
demo_result <- bars_run(d, "person", "occasion", "event")
print(demo_result)
print(demo_result$fit$patterns)
print(head(demo_result$wide))
stopifnot(abs(demo_result$audit$alpha-1)<1e-4, abs(demo_result$audit$beta-2)<1e-4)

# 2. Choose how to adjust. This synthetic example uses an RR of 2.
adjust <- bars_adjustment(d, ~ exposed, reference=list(exposed=0),
                          coefficients=c(exposed=2), scale="rr")
results <- bars_run(d,"person","occasion","event",adjustment=adjust)
print(head(results$history))
print(head(results$subjects))
print(results$audit)

# 3. Run the next line by itself at the console to try guided coefficient entry.
# guided <- bars_guide(d)
# saveRDS(guided$recipe, "bars_recipe.rds")
# repeated <- bars_guide(d, recipe=readRDS("bars_recipe.rds"))

# 4. Use your own long data in place of d. The guide asks for column names.
# mine <- bars_guide(my_data)
# Inspect mine$audit and mine$fit$summary before using mine$wide.
# mine$wide contains participant identifiers. Store it only in an authorized location.
