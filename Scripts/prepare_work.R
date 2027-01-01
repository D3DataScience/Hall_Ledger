# Run from the repository root. Public CSV downloads remain a frozen baseline.
local({
  inputs <- c(
    "roster/active_hall_candidates.csv", "roster/corrective_induction_players.csv",
    "roster/hall_of_fame_lahman_players.csv", "roster/non_hof_milestone_players.csv",
    "seasons/fangraphs_batting_seasons.csv", "seasons/fangraphs_pitching_seasons.csv",
    "photos/player_photo_manifest.csv"
  )
  work <- "_maintenance/work"
  if (!dir.exists(work)) {
    sources <- file.path("data", basename(inputs))
    missing <- sources[!file.exists(sources)]
    if (length(missing)) stop("Missing public baseline: ", paste(missing, collapse = ", "))
    # A failed copy cannot replace an existing working set.
    stage <- tempfile("init-", tmpdir = "_maintenance")
    for (part in unique(dirname(inputs))) {
      if (!dir.create(file.path(stage, part), recursive = TRUE)) stop("Cannot stage ", part)
    }
    targets <- file.path(stage, inputs)
    if (!all(file.copy(sources, targets, overwrite = FALSE)) ||
        !identical(unname(tools::md5sum(sources)), unname(tools::md5sum(targets))) ||
        !file.rename(stage, work)) stop("Cannot initialize maintenance workspace: ", stage)
  }
  missing <- inputs[!file.exists(file.path(work, inputs))]
  if (length(missing)) stop("Incomplete maintenance workspace: ", paste(missing, collapse = ", "))
})
