library(rddr)


# Temporary folder for the sample files
folder <- tempfile("rddr-example-")
dir.create(folder)

# 1. Airspace files
# .are: square from 0 to 2 degrees (coordinates are lat, lon in minutes)
writeLines(
  c(
    "4 0 0 0 0 0 0 0 0 0 0 0 0 0 BLOCK1",
    "0 0",
    "0 120",
    "120 120",
    "120 0"
  ),
  file.path(folder, "example.are")
)

# .sls: SECTOR1 = BLOCK1 between FL100 and FL200
writeLines("SECTOR1 + BLOCK1 100 200", file.path(folder, "example.sls"))

# .spc: AUAG group > AUA > elementary sector
writeLines(
  c(
    "4",
    "A;DEMO_GROUP;Demo group;AUAG;1",
    "S;DEMO_UNIT;AUA",
    "A;DEMO_UNIT;Demo unit;AUA;1",
    "S;SECTOR1;ES"
  ),
  file.path(folder, "example.spc")
)

airspaces <- init_airspaces(
  file.path(folder, "example.are"),
  file.path(folder, "example.sls"),
  file.path(folder, "example.spc"),
  airspace_type = "AUAG",
  progress = TRUE
)

# 2. Trajectory: east through the square, then back west
trajectory <- data.frame(
  id = c("FLIGHT1", "FLIGHT1", "FLIGHT1"),
  lon = c(-1, 3, -1),
  lat = c(1, 1, 1),
  altitude = c(15000, 15000, 15000),
  time_over = c(
    "2025-01-01T00:00:00Z",
    "2025-01-01T00:00:40Z",
    "2025-01-01T00:01:20Z"
  )
)
write.csv(trajectory, file.path(folder, "flights.csv"), row.names = FALSE)

flights <- read_trajectories(file.path(folder, "flights.csv"), progress = TRUE)
flights

# 3. Entry and exit profiles
profiles <- intersect_trajectories(airspaces, flights, progress = TRUE)
profiles

# Same result from the data frame directly
direct_profiles <- intersect_trajectories(airspaces, trajectory)
identical(profiles, direct_profiles)
