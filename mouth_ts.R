# mouth_ts.R
# function to extract wbm output data at the mouth of a river basin
# requires input files associated with the river network: 
#   basin ID file  
#   upstream area file

# Danielle S Grogan

library(terra)
library(RCurl)  # enables sourcing R code from github

# wbm_load()
wbm_load.script = getURL("https://raw.githubusercontent.com/daniellegrogan/WBMr/master/wbm_load.R", ssl.verifypeer=F)
eval(parse(text=wbm_load.script))

############################################################################################################
id_mouth = function(basin.ID, # gridded file with basin ID values
                    ID,       # ID of basin for which you want to find the mouth point
                    up.area)  # gridded file of upstream area. Must match network of basin.ID
  { 
  basin.up = ((basin.ID==ID)*up.area)
  m        = where.max(basin.up, values=TRUE)
  mxy      = vect(xyFromCell(object = basin.up, cell = m[2]))
  crs(mxy) = crs(up.area)
  mxy   # this returns a SpatVector object with point location of the basin mouth
}


############################################################################################################
### Output table of yearly values
mouth_ts_basins_annual = function(
    basin.ID.list,   # Vector of basin IDs
    basin.ID.grid,   # Raster of basin IDs
    up.area,         # Raster of upstream drainage area
    path,            # Directory containing WBM outputs
    varname,         # WBM variable to extract
    yrs,             # Years to extract
    out.nm = NA      # Optional CSV output filename
){
  
  # 1. Identify mouth coordinates for all basins
  mouth.xy = do.call(
    rbind,
    lapply(basin.ID.list, function(ID) {
      id_mouth(basin.ID.grid, ID, up.area)
    })
  )
  
  # 2. Load WBM data 
  wbm.data = wbm_load(path, varname, yrs)
  
  # 3. Extract all basin mouth time series at once
  mouth.data = terra::extract(wbm.data, mouth.xy, ID = FALSE)
  
  # 4. Format output
  out.table = as.data.frame(mouth.data)
  
  rownames(out.table) = as.character(basin.ID.list)
  colnames(out.table) = as.character(yrs)
  
  # 5. Optionally save output
  if (!is.na(out.nm)) {
    write.csv(out.table, out.nm)
    message(out.nm, " written to file")
  }
  
  return(out.table)
}

############################################################################################################
### Output table of monthly values

############################################################################################################
### Output table of monthly values

mouth_ts_basins_monthly = function(
    basin.ID.list, # Vector of basin IDs
    basin.ID.grid, # Raster of basin IDs
    up.area,       # Raster of upstream drainage area
    path,          # Directory containing WBM outputs
    varname,       # WBM variable to extract
    yrs,           # Years to extract
    out.nm = NA    # Optional CSV output filename
){
  
  # 1. Identify mouth locations for all basins
  mouth.xy = do.call(
    rbind,
    lapply(basin.ID.list, function(ID) {
      id_mouth(basin.ID.grid, ID, up.area)
    })
  )
  
  # 2. Load WBM data once
  wbm.data = wbm_load(path, varname, yrs)
  
  # 3. Extract all basin mouth time series at once
  mouth.data = terra::extract(
    wbm.data,
    mouth.xy,
    ID = FALSE
  )
  
  # 4. Generate monthly column names
  months = as.vector(
    outer(
      yrs,
      sprintf("%02d", 1:12),
      paste,
      sep = "-"
    )
  )
  
  # Ensure months are ordered chronologically
  months = as.vector(t(
    outer(yrs, sprintf("%02d", 1:12), paste, sep = "-")
  ))
  
  # 5. Check dimensions
  if (ncol(mouth.data) != length(months)) {
    stop("Number of WBM raster layers does not match the expected number of months.")
  }
  
  # 6. Format output
  out.table = as.data.frame(mouth.data)
  
  rownames(out.table) = as.character(basin.ID.list)
  colnames(out.table) = months
  
  # 7. Optionally save output
  if (!is.na(out.nm)) {
    write.csv(out.table, out.nm)
    message(out.nm, " written to file")
  }
  
  return(out.table)
}
