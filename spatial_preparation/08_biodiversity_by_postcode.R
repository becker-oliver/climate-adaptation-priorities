# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Aggregate GLOBIO biodiversity impairment by postcode
#
#
# Data: PBL Netherlands Environmental Assessment Agency, GLOBIOweb, Recent 2020.
# Data portal: https://globioweb.globio.info/
# Model: GLOBIO 4, https://doi.org/10.1111/gcb.14848
# Save the 2020 exports as globio_msa_2020/south.zip and north.zip.
# South: 5.85–15.10 E, 47.20–51.20 N. North: 5.85–15.10 E, 51.20–55.15 N.
# The script uses msa_area_10sec.tif and cellarea_km2_10sec.tif in both ZIPs.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(terra)
library(sf)
library(exactextractr)

root <- "."
out <- file.path(root,'01_data/risk_exposure/globio_msa_2020')
p <- st_read("../data/plz-5stellig.geojson",quiet=TRUE)
p <- st_transform(st_make_valid(p),4326)
# GLOBIO exports MSA times cell area (km2), not the unweighted MSA value.
# Source: GLOBIO_CalcOverallTerrestrialMSA.py, outRasterArea = outRaster * AreaRaster.
parts <- lapply(c('south','north'),function(part){
 z <- paste0('/vsizip/',file.path(out,paste0(part,'.zip')),'/')
 r <- c(rast(paste0(z,'msa_area_10sec.tif')),rast(paste0(z,'cellarea_km2_10sec.tif')))
 names(r) <- c('msa_area','cell_area')
 ratio <- r$msa_area/r$cell_area
 bounds <- global(ratio,c('min','max'),na.rm=TRUE)
 stopifnot(bounds[1,1]>=0,bounds[1,2]<=1.000001)
 # If a cell crosses a postcode boundary, count only the part inside the postcode.
 # Use the actual cell areas and average over cells with an MSA value.
 a <- exact_extract(r,p,function(values,coverage_fraction){
  ok <- is.finite(values$msa_area)&is.finite(values$cell_area)
  c(msa_area_sum=sum(values$msa_area[ok]*coverage_fraction[ok]),
    valid_area_km2=sum(values$cell_area[ok]*coverage_fraction[ok]))
 })
 as.data.frame(t(a))
})
totals <- parts[[1]] + parts[[2]]
biodiversity <- data.frame(
  plz = sprintf("%05d", as.integer(p$plz)),
  globio_biodiversity_impairment_2020 = with(
    totals, ifelse(valid_area_km2 > 0, 1 - msa_area_sum / valid_area_km2, NA_real_)
  )
)
write.csv(
  biodiversity, "../data/indicators/plz_globio_biodiversity_2020.csv",
  row.names = FALSE, na = ""
)
