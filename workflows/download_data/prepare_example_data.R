# The public example contains only synthetic CC0 data, so it is safe to
# regenerate locally and requires no third-party download.
source(file.path("workflows", "validation", "make_example_data.R"))

message(
  "Synthetic public inputs are ready under data/example. ",
  "For the full GPM2 validation workflow, see workflows/download_data/01_prepare_global_peatland_map.R."
)
