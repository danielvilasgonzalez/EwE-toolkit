# Common grids

Made by `scripts/05g_common_grids.R` (functions in `scripts/lib_common_grids.R`). Do not edit the maps by hand: change
`grid_regions.csv` and run 05g again.

**One lattice for every project.** Longitude/latitude (WGS84) cells whose corners sit on whole multiples of the cell size
counted from 0 E, 0 N, and region boxes snapped to whole degrees. So two regions at the same resolution share their cells
(the NW Med grid is a window of the West Med grid), and resolutions nest: 30' = 2 x 2 of 15' = 3 x 3 of 10' = 6 x 6 of 5';
10' = 4 x 4 of 2.5'. 6' (0.1 deg) nests in 30' and whole degrees only. The `workshop` grid is the ESM downscaling workshop's
target grid (0.1 deg, cell centres on round values, 1 W-7 E, 35-44 N), kept so its downscaled products can be used as they are.

Each folder `<region>_<arc-min>arcmin/` has:

- `depth.asc` - the Ecospace base map: mean depth (m) of the part of the cell below sea level, for cells with at least
  half their area below sea level (EMODnet bathymetry, 1 arc-min, exact block aggregates) and inside the region's GSAs; 0 = land or outside.
- `water_fraction.asc` - share of each cell below sea level (whole box).
- `gsa.asc` - GSA number of each water cell (0 = land or outside the West Med GSAs).

`grid_registry.csv` lists every grid (cells, corner, water cells and km2); `grid_nesting_check.csv` shows that each grid's water
fraction equals the block mean of the next finer grid; `common_grids_overview.png` shows the regions.

**Use**

- Drivers: in 05b set `ECOSPACE_GRID <- "wmed_5arcmin"` (page: Ecospace maps > Base map > Common grid); load `depth.asc` (or the
  `depth_used.asc` copy next to the drivers) as the Ecospace depth map.
- Any map onto a grid: `wmed_to_grid(raster, "nwmed_5arcmin")` (area mean when the grid is coarser, bilinear after filling the
  coast when finer, then the grid's land mask - the downscaling workshop's rule: fill the coast before interpolating, mask after).
- Ecospace outputs of a model on another grid: `wmed_asc_to_grid(list.files("<run>/asc", full.names = TRUE), "wmed_10arcmin", out_dir)`.

Separator `;`, decimal `,` in the CSV files.
