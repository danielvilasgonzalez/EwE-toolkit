# Common grids

Made by `WMed-EwEbuilder/05g_common_grids.R` (functions in `WMed-EwEbuilder/lib_common_grids.R`). Do not edit the maps by hand: change
`grid_regions.csv` and run 05g again.

**One lattice for every project.** Longitude/latitude (WGS84) cells whose corners sit on whole multiples of the cell size
counted from 0 E, 0 N, and region boxes snapped to whole degrees. So two regions at the same resolution share their cells
(the NW Med grid is a window of the West Med grid), and resolutions nest: 30' = 2 x 2 of 15' = 3 x 3 of 10' = 6 x 6 of 5';
10' = 4 x 4 of 2.5'. 6' (0.1 deg) nests in 30' and whole degrees only. The `workshop` grid is the ESM downscaling workshop's
target grid (0.1 deg, cell centres on round values, 1 W-7 E, 35-44 N), kept so its downscaled products can be used as they are.

Each folder `<region>_<arc-min>arcmin/` has:

- `depth.asc` - the Ecospace base map: mean depth (m) of the part of each water cell below sea level (EMODnet bathymetry,
  1 arc-min, exact block aggregates); 0 = land or outside the region. Water cells: share below sea level at least the grid's
  threshold (chosen per grid so that the area of the water cells equals the true sea area of the region: `water_threshold`,
  `area_ratio` in the registry), most of their sea inside the region's GSAs, and connected to the open sea (lagoons cut off at
  this cell size are set to land).
- `sea_fraction.asc` - the true sea share of each water cell (1 offshore, less on the coast). Load it in Ecospace as a habitat
  map for all groups so each coastal cell's capacity matches the sea it really holds.
- `coast.asc` - 0 land/outside, 1 sea, 2 coastal water cell (part land), 3 coastal sea set to land, 4 isolated water set to land.
- `water_fraction.asc` - share of each cell below sea level (whole box).
- `gsa.asc` - GSA number of each water cell (0 = land or outside the West Med GSAs).

`grid_registry.csv` lists every grid (cells, corner, water cells, true sea area and the share of the 0-50 m and 50-200 m seabed
kept in water cells: the coastal strip is the part a coarse grid represents worst - use 5 or 2.5 arc-min where it matters); `grid_nesting_check.csv` shows that each grid's water
fraction equals the block mean of the next finer grid; `common_grids_overview.png` shows the regions.

**Use**

- Drivers: in 05b set `ECOSPACE_GRID <- "wmed_5arcmin"` (page: Ecospace maps > Base map > Common grid); load `depth.asc` (or the
  `depth_used.asc` copy next to the drivers) as the Ecospace depth map.
- Any map onto a grid: `wmed_to_grid(raster, "nwmed_5arcmin")` (area mean when the grid is coarser, bilinear after filling the
  coast when finer, then the grid's land mask - the downscaling workshop's rule: fill the coast before interpolating, mask after).
- Ecospace outputs of a model on another grid: `wmed_asc_to_grid(list.files("<run>/asc", full.names = TRUE), "wmed_10arcmin", out_dir)`.

Separator `;`, decimal `,` in the CSV files.
