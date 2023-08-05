missing_in_trait_dt <- trait_dt[!.(crop, questioncode) %in% entry_dt_trait_0[, .(crops, questioncode)], .(crop, questioncode)]
unique(missing_in_trait_dt)

missing_in_unit_dt <- unit_dt[!.(crop, region, uomcode) %in% entry_dt_trait_0[, .(crops, region, uomcode)], .(crop, region, uomcode)]
unique(missing_in_unit_dt)


