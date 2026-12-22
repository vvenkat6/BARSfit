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

# 3. Alternatively, learn the effects and select the lowest-risk observed profile.
learned <- bars_learn(d, event ~ exposed, reference="minimum")
print(learned$reference)
print(learned$reference_info)
learned_result <- bars_run(d,"person","occasion","event",adjustment=learned)
print(learned_result$audit)

# 4. Restrict the reference search while keeping the same model and history.
# This synthetic example intentionally excludes the lower-risk group from
# the search. The explicit cap limits its affected contributions to one.
d$pool <- d$exposed==1
restricted <- bars_learn(d, event ~ exposed, reference="restricted_minimum",
                         reference_eligible=d$pool, below_one="cap")
restricted_result <- bars_score(d,demo_result$fit,"person","occasion",adjustment=restricted)
print(restricted$reference)
print(restricted_result$audit)
stopifnot(restricted$training$observed==nrow(d),restricted$reference$exposed==1,
          restricted_result$audit$events_capped==10)

# 5. Run the next line by itself at the console to try guided coefficient entry.
# Enter fixed values or type :minimum or :restricted_minimum at the first
# reference prompt. For the restricted example above use estimate, exposed,
# :restricted_minimum, cap, a blank model flag, then pool.
# guided <- bars_guide(d)
# saveRDS(guided$recipe, "bars_recipe.rds")
# repeated <- bars_guide(d, recipe=readRDS("bars_recipe.rds"))

# 6. Use your own long data in place of d. The guide asks for column names.
# mine <- bars_guide(my_data)
# Inspect mine$audit and mine$fit$summary before using mine$wide.
# mine$wide contains participant identifiers. Store it only in an authorized location.
