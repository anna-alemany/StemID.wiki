### Add plot_filtering_RaceID() function?


![img](http://snag.gy/zrC8uT.jpg)
See [Example image](http://snag.gy/zrC8uT.jpg)

### Code with 2 dependencies
```

percentage_formatter <-function (x, digitz = 3) {
	a = paste(100 * iround(x, digitz), "%", sep = " ")
	a[a == "NaN %"] = NaN
	a[a == "NA %"] = NA
	return(a)
}

pc_TRUE <- function(logical_vector, percentify =T) { # Percentage of true values in a logical vector, parsed as text (useful for reports.)
	out = sum(logical_vector, na.rm=T) / length(logical_vector)
	if (percentify) {out = percentage_formatter (out) }
	return(out)
	}


plot_filtering_RaceID <- function(sc=sc, minexpr=p$minexpr, minnumber = p$minnumber) {
  GeneExpression = log10(rowSums(sc@expdata)+1)
  GeneOccurences = rowSums(sc@expdata>0)
  GeneOccurence_above_MinEx = rowSums(sc@expdata > minexpr)
  index = GeneOccurence_above_MinEx >= minnumber
  
  coll = (index)+2
  sub = kollapse(pc_TRUE(index)," or ", sum(index), " genes have ", minexpr, "+ reads in ", minnumber, "+ cells.")
  plot(jitter(GeneOccurences, amount = .5) ~ GeneExpression , pch=".", main ="GeneFiltering", col = coll, sub = sub, xlab = "log10(Transcript Count+1)", ylab = "Expressed in so many cells" )
}

```