common_cols <- intersect(names(unit_dt), names(entry_dt_trait_0))
> print(common_cols)
[1] "region"
> setkey(unit_dt, crop, region, unit_new)
Error in setkeyv(x, cols, verbose = verbose, physical = physical) : 
  some columns are not in the data.table: unit_new
> setkey(entry_dt_trait_0, crops, region, unit_new)
Error in setkeyv(x, cols, verbose = verbose, physical = physical) : 
  some columns are not in the data.table: unit_new