# The public example contains only synthetic CC0 data, so it is safe to
# regenerate locally and requires no third-party download.
source(file.path("R", "make_example_data.R"))

message(
  "Synthetic public inputs are ready under data/example. ",
  "For the full GPM2 validation workflow, see R/01_download_global_peatland_map.R."
)
