# R/map_utils.R
# Downloads, simplifies, and caches US state geometry as an sf object.
# Territories (AS, GU, MP, PR, VI) are excluded; geometry is projected to WGS84.

get_cached_states_map <- function(force = FALSE) {
  if (file.exists(MAP_CACHE_FILE) && !force) return(readRDS(MAP_CACHE_FILE))

  states_sf <- tigris::states(cb = TRUE, year = 2024, class = "sf") |>
    filter(!STUSPS %in% c("AS", "GU", "MP", "PR", "VI")) |>
    sf::st_transform(4326) |>
    select(state_abbr = STUSPS, area = NAME, geometry)

  states_sf <- rmapshaper::ms_simplify(states_sf, keep = 0.08, keep_shapes = TRUE) |>
    sf::st_make_valid() |>
    sf::st_cast("MULTIPOLYGON")

  saveRDS(states_sf, MAP_CACHE_FILE)
  states_sf
}
