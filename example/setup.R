# This script should be run by a server instance!
library(sdclink.server)

serve(
  files = c(lookup = "lookup.csv"),
  pipe = "sdclink",
  sddl = default_security(), # use `allow_user()` to allow only a specific user
  log_path = "sdclink.log",  # log output is written here
  rate_limit = 30,           # to limit the request frequency
  max_len = 10485760         # to limit the request size
)