library(sdclink)

survey <- read.csv("example/anon_data.csv")
context <- read.csv("example/context.csv")

print(head(survey))
print(head(context))

sdc_is_alive()
sdc_link(survey, context, by = c("pid" = "ags"), type = "ags")
