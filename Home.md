missing_in_trait_dt <- trait_dt[!entry_dt_trait_0]
unique(missing_in_trait_dt[, .(crop, questioncode)])


setkey(unit_dt, crop, region, uomcode)
setkey(entry_dt_trait_0, crops, region, uomcode)

missing_in_unit_dt <- unit_dt[!entry_dt_trait_0]
unique(missing_in_unit_dt[, .(crop, region, uomcode)])

> missing_in_trait_dt <- trait_dt[!entry_dt_trait_0]
> unique(missing_in_trait_dt[, .(crop, questioncode)])
       crop questioncode
1: Soybeans       MST_BE
2: Soybeans       TWT_BE
> setkey(unit_dt, crop, region, uomcode)
Error in setkeyv(x, cols, verbose = verbose, physical = physical) : 
  some columns are not in the data.table: uomcode