# General infobox-country fallback for every matched profile still missing a flag.
local({
  status <- system2('python',c(shQuote('scripts/chess/resolve_historical_countries.py'),'--fetch'))
  if (status!=0L) stop('Country fallback stopped; requests and completed matches are cached. Ratings unchanged.')
  status <- system2('python',shQuote('scripts/chess/apply_cached_nationalities.py'))
  if (status!=0L) stop('Cached nationality fallback stopped. Ratings unchanged.')
  try(beepr::beep(1),silent=TRUE)
})
