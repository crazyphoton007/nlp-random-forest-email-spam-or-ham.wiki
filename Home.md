entry_dt_trait_1 <- merge(merge(entry_dt_trait_0,
+                                 trait_dt,
+                                 by.x=c("crops","questioncode"),
+                                 by.y=c("crop","questioncode")
+ )[,value:=as.numeric(value),],
+ unit_dt,
+ by.x=c("region","crops","uomcode"),
+ by.y=c("region","crop","unit_old")
+ )[
+ ][,value:=round(value*adjustment,2),
+ ]
Warning message:
In eval(jsub, SDenv, parent.frame()) : NAs introduced by coercion