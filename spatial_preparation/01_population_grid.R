# ============================================================
# Create national 100 m population raster
#
# Source: Statistical Offices of the Federation and the Länder (2015).
# Zensus 2011, Einwohnerzahl im 100-Meter-Gitter, version 1.
# Download under “Daten des Zensus 2011”:
# https://www.destatis.de/DE/Themen/Gesellschaft-Umwelt/Bevoelkerung/Zensus2022/_publikationen.html
# Input: population_100m/Zensus2011_Einwohnerzahl_100m_Gitter.csv.
# Output: population_100m/zensus_population_100m.tif (EPSG:3035).
# ============================================================

# Load packages
library(fs)

# ------------------------------------------------------------
# 1. Paths
# ------------------------------------------------------------

population_csv <- "01_data/risk_exposure/population_100m/Zensus2011_Einwohnerzahl_100m_Gitter.csv"

output_dir <- path_dir(population_csv)

output_tif <- path(
  output_dir,
  "zensus_population_100m.tif"
)

population_vrt <- path(
  output_dir,
  "zensus_population_points.vrt"
)

dir_create(output_dir)


# ------------------------------------------------------------
# 2. Find the outermost cell centres in the CSV
#
# Columns:
# 1 Gitter_ID_100m
# 2 x_mp_100m
# 3 y_mp_100m
# 4 Einwohner
# ------------------------------------------------------------

awk_program <- paste0(
  'BEGIN { FS=";" } ',
  'NR == 2 { ',
  'xmin=$2; xmax=$2; ymin=$3; ymax=$3; ',
  '} ',
  'NR > 1 { ',
  'x=$2; y=$3; ',
  'if (x < xmin) xmin=x; ',
  'if (x > xmax) xmax=x; ',
  'if (y < ymin) ymin=y; ',
  'if (y > ymax) ymax=y; ',
  '} ',
  'END { ',
  'printf "%.0f\\t%.0f\\t%.0f\\t%.0f\\n", ',
  'xmin, xmax, ymin, ymax ',
  '}'
)

scan_result <- processx::run(
  command = "awk",
  args = c(awk_program, population_csv)
)

extent_values <- strsplit(
  trimws(scan_result$stdout),
  "\t"
)[[1]]

extent_values <- as.numeric(extent_values)

names(extent_values) <- c(
  "xmin_center",
  "xmax_center",
  "ymin_center",
  "ymax_center"
)


# ------------------------------------------------------------
# 3. Calculate raster boundaries
#
# Coordinates describe cell centres.
# Therefore, raster boundaries lie 50 m outside the
# outermost cell centres.
# ------------------------------------------------------------

xmin <- extent_values["xmin_center"] - 50
xmax <- extent_values["xmax_center"] + 50
ymin <- extent_values["ymin_center"] - 50
ymax <- extent_values["ymax_center"] + 50

# ------------------------------------------------------------
# 4. Tell GDAL which columns contain coordinates and population counts
#
# EPSG:3035:
# ETRS89 / LAEA Europe
# ------------------------------------------------------------

csv_xml_path <- gsub("&", "&amp;", path_file(population_csv))
csv_xml_path <- gsub("<", "&lt;", csv_xml_path)
csv_xml_path <- gsub(">", "&gt;", csv_xml_path)

vrt_text <- paste0(
  "<OGRVRTDataSource>\n",
  "  <OGRVRTLayer name=\"population\">\n",
  "    <SrcDataSource relativeToVRT=\"1\">",
  csv_xml_path,
  "</SrcDataSource>\n",
  "    <SrcLayer>",
  path_ext_remove(path_file(population_csv)),
  "</SrcLayer>\n",
  "    <GeometryType>wkbPoint</GeometryType>\n",
  "    <LayerSRS>EPSG:3035</LayerSRS>\n",
  "    <GeometryField ",
  "encoding=\"PointFromColumns\" ",
  "x=\"x_mp_100m\" ",
  "y=\"y_mp_100m\"/>\n",
  "    <Field name=\"Gitter_ID_100m\" type=\"String\"/>\n",
  "    <Field name=\"x_mp_100m\" type=\"Integer\"/>\n",
  "    <Field name=\"y_mp_100m\" type=\"Integer\"/>\n",
  "    <Field name=\"Einwohner\" type=\"Integer\"/>\n",
  "  </OGRVRTLayer>\n",
  "</OGRVRTDataSource>\n"
)

writeLines(vrt_text, population_vrt)


# ------------------------------------------------------------
# 5. Rasterize population
#
# Negative population values such as -1 are excluded.
# All remaining empty raster cells receive value 0.
# ------------------------------------------------------------

if (file_exists(output_tif)) {
  file_delete(output_tif)
}

rasterize_args <- c(
  "-of", "GTiff",
  "-ot", "UInt32",
  
  "-a", "Einwohner",
  "-where", "Einwohner >= 0",
  
  "-a_srs", "EPSG:3035",
  
  "-te",
  format(xmin, scientific = FALSE),
  format(ymin, scientific = FALSE),
  format(xmax, scientific = FALSE),
  format(ymax, scientific = FALSE),
  
  "-tr", "100", "100",
  "-init", "0",
  
  "-co", "TILED=YES",
  "-co", "BLOCKXSIZE=512",
  "-co", "BLOCKYSIZE=512",
  "-co", "COMPRESS=ZSTD",
  "-co", "BIGTIFF=IF_SAFER",
  "-co", "SPARSE_OK=YES",
  "-co", "NUM_THREADS=ALL_CPUS",
  
  population_vrt,
  output_tif
)


processx::run(
  command = "gdal_rasterize",
  args = rasterize_args
)
