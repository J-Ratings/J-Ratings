# Run from the J-Ratings root. Creates a private local archive only.
local({
  script <- "scripts/chess/chess_action.py"
  if (!file.exists(script)) stop("Set your working directory to J-Ratings first.")
  status <- system2("python", c(script, "package"))
  if (status != 0L) stop("Could not package the chess checkpoint.")
  cat("Keep this file private. Nothing was uploaded.\n")
  beepr::beep(1)
})
