# test-FLStock.R - DESC
# /test-FLStock.R

# Copyright European Union, 2017
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# dimnames.FLStock for an stock in biomass #42 

data(ple4)

stk <- ple4[1,]

dimnames(stk) <- list(age='all')

validObject(stk)

expect_validclass(ssb(ple4), "FLQuant")

# FLS {{{

test_that("FLS: computeLandings, computeDiscards and computeStock", {
  expect_equal(computeLandings(ple4),
    quantSums(landings.n(ple4) * landings.wt(ple4)))
  expect_equal(computeDiscards(ple4),
    quantSums(discards.n(ple4) * discards.wt(ple4)))
  expect_equal(computeStock(ple4),
    quantSums(stock.n(ple4) * stock.wt(ple4)))
})

test_that("FLS: computeCatch returns the requested slot", {
  expect_equal(computeCatch(ple4, slot="catch"),
    quantSums(catch.n(ple4) * catch.wt(ple4)))
  expect_equal(computeCatch(ple4, slot="n"),
    landings.n(ple4) + discards.n(ple4))

  both <- computeCatch(ple4, slot="both")
  expect_named(both, c("catch.wt", "catch.n", "catch"))
  expect_equal(both$catch, computeCatch(ple4, slot="catch"))

  all <- computeCatch(ple4, slot="all")
  expect_named(all, c("catch.wt", "catch.n", "catch", "landings", "discards"))
  expect_equal(all$landings, computeLandings(ple4))
  expect_equal(all$discards, computeDiscards(ple4))
})

test_that("FLS: computeCatch rejects an invalid slot", {
  expect_error(computeCatch(ple4, slot="foo"))
})

test_that("FLS: harvest getter checks units", {
  expect_equal(harvest(ple4), harvest(ple4, index="f"))
  expect_error(harvest(ple4, index="hr"), "do not match")
})

test_that("FLS: harvest<- sets units, values and the slot", {
  x <- ple4
  harvest(x) <- "hr"
  expect_equal(units(harvest(x)), "hr")

  x <- ple4
  harvest(x) <- harvest(ple4) * 2
  expect_equal(c(harvest(x)), c(harvest(ple4)) * 2)

  x <- ple4
  harvest(x) <- 0.5
  expect_true(all(c(harvest(x)) == 0.5))
})

test_that("FLS: z adds m to harvest, and needs units of 'f'", {
  expect_equal(z(ple4), m(ple4) + harvest(ple4))
  x <- ple4
  units(harvest(x)) <- "hr"
  expect_error(z(x), "exploitation rate")
})

test_that("FLS: trim by year and age updates range", {
  yr <- trim(ple4, year=1990:1995)
  expect_equal(dims(yr)$minyear, 1990)
  expect_equal(dims(yr)$maxyear, 1995)
  expect_equal(dim(stock.n(yr))[2], 6)
  expect_equal(c(computeStock(yr)), c(stock(yr)))

  ag <- trim(ple4, age=1:4)
  expect_equal(dims(ag)$max, 4)
  expect_equal(dims(ag)$min, 1)
  expect_true(is.na(range(ag, "plusgroup")))
  expect_equal(dim(catch.n(ag))[1], 4)
})

test_that("FLS: metrics returns named quantities", {
  res <- metrics(ple4)
  expect_equal(names(res)[1:5], c("Rec", "SSB", "Catch", "Landings", "Discards"))
  expect_equal(res$SSB, ssb(ple4))
  expect_equal(res$Catch, catch(ple4))
})

test_that("FLS: metrics drops F when harvest is a rate", {
  x <- ple4
  units(harvest(x)) <- "hr"
  expect_false("F" %in% names(metrics(x)))
  expect_true("HR" %in% names(metrics(x)))
})

test_that("FLS: catch<- assigns several slots at once", {
  x <- ple4
  catch(x) <- FLQuants(catch=catch(ple4) * 2, catch.n=catch.n(ple4) * 2)
  expect_equal(catch(x), catch(ple4) * 2)
  expect_equal(catch.n(x), catch.n(ple4) * 2)
  expect_equal(stock.n(x), stock.n(ple4))
})

test_that("FLS: standardUnits gives standard units per slot", {
  un <- standardUnits(ple4)
  expect_equal(un$catch, "t")
  expect_equal(un$stock.n, "1000")
  expect_equal(un$catch.wt, "kg")
  expect_equal(un$harvest, "f")
  expect_equal(un$m, "m")
  expect_equal(un$mat, "")
  expect_equal(standardUnits(ple4, harvest="hr")$harvest, "hr")
})

test_that("FLS: dbind joins two objects along unit", {
  res <- dbind(ple4, ple4, dim=3)
  expect_equal(dim(res)[3], 2)
  expect_equal(name(res), name(ple4))
  expect_equal(desc(res), desc(ple4))
})

# }}}

# FLStock constructors {{{

test_that("FLStock: builds an empty valid object from an FLQuant", {
  q <- FLQuant(array(1, dim=c(5, 10)), dimnames=list(age=1:5, year=2000:2009))
  res <- FLStock(q)
  expect_validclass(res, "FLStock")
  expect_equal(dims(res)$min, 1)
  expect_equal(dims(res)$max, 5)
  expect_equal(dims(res)$minyear, 2000)
  expect_equal(dims(res)$maxyear, 2009)
  expect_true(all(is.na(c(stock.n(res)))))
})

test_that("FLStock: builds from named slots and FLQuants", {
  q <- FLQuant(array(2, dim=c(5, 10)), dimnames=list(age=1:5, year=2000:2009))
  res <- FLStock(stock.n=q)
  expect_equal(stock.n(res), q)
  res2 <- FLStock(FLQuants(stock.n=q))
  expect_equal(stock.n(res2), q)
})

test_that("FLStock: is.FLStock", {
  expect_true(is.FLStock(ple4))
  expect_false(is.FLStock(stock.n(ple4)))
})

# }}}

# biomass {{{

test_that("ssb: equals stock.n * stock.wt * mat when spawning fractions are 0", {
  expect_equal(ssb(ple4), quantSums(stock.n(ple4) * stock.wt(ple4) * mat(ple4)))
})

test_that("ssb: byage keeps ages and sums to the total", {
  ba <- ssb(ple4, byage=TRUE)
  expect_equal(dim(ba)[1], 10)
  expect_equal(quantSums(ba), ssb(ple4))
})

test_that("ssb: extra arguments overwrite slots", {
  expect_true(all(c(ssb(ple4, mat=0)) == 0))
})

test_that("ssb_start and biomass_end use the spawning timing", {
  expect_equal(ssb_start(ple4),
    quantSums(stock.n(ple4) * stock.wt(ple4) * mat(ple4)))

  expect_equal(biomass_end(ple4),
    quantSums(stock.n(ple4) * exp(-(harvest(ple4) + m(ple4))) *
      stock.wt(ple4)))
})

test_that("ssb_end: F and M applied in full at the end of the year", {
  expect_equal(ssb_end(ple4),
    quantSums(stock.n(ple4) * exp(-(harvest(ple4) + m(ple4))) *
      stock.wt(ple4) * mat(ple4)))
})

test_that("biomass timing: start and end of year use F and M fractions 0 and 1", {
  for (case in list(c(0.3, 0.5), c(0.6, 0.5))) {
    x <- ple4
    harvest.spwn(x)[] <- case[1]
    m.spwn(x)[] <- case[2]
    expect_equal(ssb_start(x),
      quantSums(stock.n(x) * stock.wt(x) * mat(x)))
    expect_equal(ssb_end(x),
      quantSums(stock.n(x) * exp(-(harvest(x) + m(x))) * stock.wt(x) * mat(x)))
  }
})

test_that("biomass timing: ssb uses F and M fractions at spawning", {
  for (case in list(c(0.3, 0.5), c(0.6, 0.5))) {
    x <- ple4
    harvest.spwn(x)[] <- case[1]
    m.spwn(x)[] <- case[2]
    expect_equal(ssb(x), quantSums(stock.n(x) *
      exp(-(harvest(x) * case[1] + m(x) * case[2])) * stock.wt(x) * mat(x)))
  }
})

test_that("biomass timing: ssb_time and biomass_time at the year boundaries", {
  x <- ple4
  harvest.spwn(x)[] <- 0.3
  m.spwn(x)[] <- 0.5
  expect_equal(ssb_time(x, 0), ssb_start(x))
  expect_equal(ssb_time(x, 1), ssb_end(x))
  expect_equal(biomass_time(x, 1), biomass_end(x))
  expect_equal(ssb_time(x, 0.5), ssb(x))
})

test_that("biomass timing: ssb_time at an intermediate time", {
  x <- ple4
  harvest.spwn(x)[] <- 0.3
  m.spwn(x)[] <- 0.5
  sh <- (0.5 - 0.3) / (1 - 0.3)
  ph <- (0.4 - sh) / (1 - sh)
  expect_equal(ssb_time(x, 0.4), quantSums(stock.n(x) *
    exp(-(harvest(x) * ph + m(x) * 0.4)) * stock.wt(x) * mat(x)))
  expect_error(ssb_time(x, 1.5))
  expect_error(biomass_time(x, -0.1))
})

test_that("biomass timing: F applied at an intermediate time is interpolated", {
  x <- ple4
  harvest.spwn(x)[] <- 0.3
  m.spwn(x)[] <- 0.5
  # F uniform from sh = (0.5 - 0.3) / (1 - 0.3) to the year end
  sh <- (0.5 - 0.3) / (1 - 0.3)
  ph <- (0.4 - sh) / (1 - sh)
  expect_equal(FLCore:::.biomass(n=stock.n(x), h=harvest(x),
    hs=harvest.spwn(x), m=m(x), ms=m.spwn(x), wt=stock.wt(x), sel=mat(x),
    time=0.4),
    quantSums(stock.n(x) * exp(-(harvest(x) * ph + m(x) * 0.4)) *
      stock.wt(x) * mat(x)))
})


test_that("vb and exb compute biomass using the selectivity given", {
  expect_equal(vb(ple4, sel=catch.sel(ple4)),
    quantSums(stock.n(ple4) * stock.wt(ple4) * catch.sel(ple4)))
  expect_equal(vb(ple4), vb(ple4, sel=catch.sel(ple4)))
  expect_equal(exb(ple4),
    quantSums(stock.n(ple4) * catch.wt(ple4) * catch.sel(ple4)))
})

test_that("tsb: total stock biomass, no selectivity or maturity", {
  expect_equal(tsb(ple4), quantSums(stock.n(ple4) * stock.wt(ple4)))
})

test_that("ssb_next projects ssb one year beyond the last", {
  res <- ssb_next(ple4)
  expect_equal(tail(dimnames(res)$year, 1), "2018")
  expect_true(all(is.finite(c(res))))
})

test_that("ssf: female spawning stock numbers", {
  expect_equal(ssf(ple4), quantSums(stock.n(ple4) * mat(ple4)))
})

test_that("ssbpurec needs start and end together", {
  expect_error(ssbpurec(ple4, start=1990), "must be supplied together")
  expect_error(ssbpurec(ple4, end=1990), "must be supplied together")
})

test_that("depletion: ssb relative to the first year by default", {
  dep <- depletion(ple4)
  expect_equal(c(dep[, 1]), 1)
  expect_equal(c(dep), c(ssb(ple4) / c(ssb(ple4)[, 1])))
})

test_that("catchMature and catchInmature add up to catch", {
  expect_equal(catchMature(ple4) + catchInmature(ple4),
    quantSums(catch.n(ple4) * catch.wt(ple4)))
})

test_that("sop: stock (or catch) biomass over total slot is 1", {
  expect_equal(sop(ple4, "stock"), quantSums(stock.n(ple4) * stock.wt(ple4)) /
    stock(ple4))
  expect_equal(c(sop(ple4, "stock")), rep(1, 61), tolerance=1e-6)
})

# }}}

# fbar, mortality and ratios {{{

test_that("fbar: mean F over minfbar:maxfbar by default and when given", {
  expect_equal(fbar(ple4), quantMeans(harvest(ple4)[ac(2:6),]))
  expect_equal(fbar(ple4, min=1, max=10), quantMeans(harvest(ple4)))
})

test_that("zbar: mean Z over minfbar:maxfbar", {
  expect_equal(zbar(ple4), quantMeans(z(ple4)[ac(2:6),]))
})

test_that("hr: mean harvest rate over fbar ages, units 'hr'", {
  res <- hr(ple4)
  expect_equal(units(res), "hr")
  hrs <- catch.n(ple4) * catch.wt(ple4) / (stock.n(ple4) * stock.wt(ple4))
  expect_equal(c(res), c(quantMeans(hrs[ac(2:6),])))
})

test_that("mbar: mean m over minfbar:maxfbar", {
  expect_equal(mbar(ple4), quantMeans(m(ple4)[ac(2:6),]))
})

test_that("meanage and meanwt are weighted by stock numbers", {
  expect_equal(meanage(ple4),
    quantSums(stock.n(ple4) * ages(ple4)) / quantSums(stock.n(ple4)))
  expect_equal(units(meanage(ple4)), "")
  expect_equal(meanwt(ple4),
    quantSums(stock.n(ple4) * stock.wt(ple4)) / quantSums(stock.n(ple4)))
})

test_that("discards.ratio gives discards as a proportion of catch numbers", {
  expect_equal(discards.ratio(ple4), discards.n(ple4) /
    (landings.n(ple4) + discards.n(ple4)))
  expect_equal(discards.ratio(ple4, wts=TRUE),
    (discards.n(ple4) * discards.wt(ple4)) /
    ((landings.n(ple4) * landings.wt(ple4)) +
     (discards.n(ple4) * discards.wt(ple4))))
})

test_that("discards.ratio<- sets landings and discards numbers", {
  x <- ple4
  discards.ratio(x) <- 0.5
  expect_equal(c(discards.ratio(x)), rep(0.5, length(c(discards.ratio(x)))))
})

test_that("discardsRatio returns each of its three measures", {
  expect_equal(discardsRatio(ple4, "numbers"),
    discards.n(ple4) / catch.n(ple4))
  expect_equal(discardsRatio(ple4, "weight"),
    (discards.n(ple4) * discards.wt(ple4)) /
    (catch.n(ple4) * catch.wt(ple4)))
  expect_equal(discardsRatio(ple4, "total"),
    discards(ple4) / (landings(ple4) + discards(ple4)))
})

test_that("catch.sel scales to a max of 1 for each unit and year", {
  sel <- catch.sel(ple4)
  expect_equal(c(apply(sel, 2:6, max)), rep(1, 61), tolerance=1e-6)

  stk <- simplify[["30"]]
  sel2 <- catch.sel(stk)
  mx <- apply(sel2, c(2, 3, 5, 6), max)
  expect_equal(c(mx), rep(1, length(mx)), tolerance=1e-6)
})

test_that("discards.sel and landings.sel are scaled to a max of 1", {
  ds <- discards.sel(ple4)
  ls <- landings.sel(ple4)
  expect_true(all(c(ds) >= 0 & c(ds) <= 1))
  expect_true(all(c(ls) >= 0 & c(ls) <= 1))
  expect_equal(c(apply(ls, 2:6, max)), rep(1, 61), tolerance=1e-6)
})

test_that("fapex: maximum F across ages", {
  expect_equal(fapex(ple4), apply(harvest(ple4), 2:6, max))
})

test_that("Fwanted and Funwanted partition the mean F", {
  expect_equal(Fwanted(ple4) + Funwanted(ple4), quantMeans(harvest(ple4)),
    tolerance=1e-6)
})

test_that("fec: fecundity-weighted survivors, units ''", {
  res <- fec(ple4)
  expect_equal(units(res), "")
  expect_equal(c(res), c(stock.n(ple4) * stock.wt(ple4) * mat(ple4)))
})

test_that("ssf: female spawning numbers with units 'hr'", {
  x <- ple4
  units(harvest(x)) <- "hr"
  expect_equal(ssf(x), quantSums(stock.n(x) * mat(x)))
})

test_that("survprob: survival by year and by cohort", {
  expect_equal(survprob(ple4), survprob(m(ple4)))
  expect_equal(survprob(ple4, by="cohort"), survprob(FLCohort(m(ple4))))
})

test_that("r: intrinsic growth rate is returned as a valid FLQuant", {
  expect_validclass(r(ple4), "FLQuant")
})

test_that("sp: surplus production with and without relative scaling", {
  expect_equal(sp(ple4), sp(stock(ple4), catch(ple4)))
  expect_equal(sp(ple4, rel=FALSE), sp(stock(ple4), catch(ple4), rel=FALSE))
  expect_equal(dim(sp(ple4))[2], 60)
})

test_that("sr: recruitment and ssb series aligned by rec.age", {
  res <- sr(ple4)
  expect_named(res, c("rec", "ssb"))
  expect_equal(dimnames(res$rec)$year, as.character(1958:2017))
  expect_equal(dimnames(res$ssb)$year, as.character(1957:2016))
  expect_equal(c(res$rec), c(stock.n(ple4)[1, ac(1958:2017)]))
  expect_error(sr(ple4, rec.age=0), "less than minimum age")
})

# }}}

# indexing and subsetting {{{

test_that("[: subsets years and ages and keeps the range in sync", {
  yr <- ple4[, ac(1990:2000)]
  expect_validclass(yr, "FLStock")
  expect_equal(dims(yr)$minyear, 1990)
  expect_equal(dims(yr)$maxyear, 2000)
  expect_equal(c(stock(yr)), c(computeStock(yr)))

  ag <- ple4[1:3, ]
  expect_equal(dims(ag)$max, 3)
  expect_equal(c(catch(ag)), c(computeCatch(ag)))
})

test_that("[<-: assigns FLStock values into a subset", {
  x <- ple4
  x[, ac(2000)] <- ple4[, ac(1999)]
  expect_equal(c(stock.n(x)[, ac(2000)]), c(stock.n(ple4)[, ac(1999)]))
  expect_equal(c(stock.n(x)[, ac(1999)]), c(stock.n(ple4)[, ac(1999)]))
})

test_that("rec: recruitment at the minimum age", {
  expect_equal(rec(ple4), stock.n(ple4)[1, ])
  x <- ple4
  rec(x) <- rec(ple4) * 2
  expect_equal(c(rec(x)), c(rec(ple4)) * 2)
  expect_equal(c(rec(x)), c(stock.n(x)[1, ]))
  expect_error(rec(x) <- stock.n(x), "single 'age'")
})

test_that("+: adds two FLStocks and keeps rates and units of harvest", {
  res <- ple4 + ple4
  expect_equal(c(stock.n(res)), c(stock.n(ple4)) * 2)
  expect_equal(m(res), m(ple4))
  expect_equal(units(harvest(res)), "f")
})

test_that("expand: adds units and areas, keeps age range", {
  res <- expand(ple4, unit=c("F", "M"), area=1:2)
  expect_equal(dim(res)[c(3, 5)], c(2, 2))
  expect_equal(dims(res)$min, dims(ple4)$min)
  expect_equal(dims(res)$max, dims(ple4)$max)
  expect_validclass(res, "FLStock")
})

test_that("dimnames<-: renames age dimension and updates range", {
  x <- ple4[1, ]
  dimnames(x) <- list(age="all")
  expect_validclass(x, "FLStock")
  expect_equal(dimnames(stock.n(x))$age, "all")

  y <- ple4
  dimnames(y) <- list(age=as.character(2:11))
  expect_equal(dims(y)$min, 2)
  expect_equal(dims(y)$max, 11)
})

test_that("wt<-: is defunct and warns, recycling a single year over years", {
  x <- ple4
  w <- stock.wt(ple4)[, 1]
  expect_warning(wt(x) <- w, "defunct")
  expect_equal(c(stock.wt(x)), rep(c(w), 61))
})

test_that("dim: age, year, unit, season, area and iter", {
  expect_equal(dim(ple4), c(10, 61, 1, 1, 1, 1))
  expect_equal(dim(ple4_iters)[6], 10)
  expect_equal(dim(expand(ple4, unit=c("F", "M")))[3], 2)
})

# }}}

# simplify and friends {{{

test_that("nounit: sums over units", {
  stk <- simplify[["30"]]
  res <- nounit(stk)
  expect_equal(dim(res)[3], 1)
  expect_equal(c(stock.n(res)), c(unitSums(stock.n(stk))))
  expect_equal(c(catch.n(res)), c(unitSums(catch.n(stk))))
})

test_that("noseason: sums catch numbers over seasons", {
  stk <- simplify[["30"]]
  res <- noseason(stk)
  expect_equal(dim(res)[4], 1)
  expect_equal(c(catch.n(res)), c(seasonSums(catch.n(stk))))
})

test_that("noarea: sums numbers over areas", {
  stk <- simplify[["30"]]
  res <- noarea(stk)
  expect_equal(dim(res)[5], 1)
  expect_equal(c(stock.n(res)), c(areaSums(stock.n(stk))))
  expect_equal(c(catch.n(res)), c(areaSums(catch.n(stk))))
})

test_that("simplify: collapses all extra dimensions, or returns object if flat", {
  stk <- simplify[["30"]]
  res <- simplify(stk)
  expect_equal(dim(res)[3:5], c(1, 1, 1))
  expect_validclass(res, "FLStock")
  expect_identical(simplify(ple4), ple4)
  expect_equal(units(harvest(res)), "f")
})

test_that("ruleset: returns all rules, or a subset when named", {
  rs <- ruleset(ple4)
  expect_true(all(c("anyna", "catch.wt", "mat", "harvest", "cohorts", "uoms") %in%
    names(rs)))
  expect_equal(names(ruleset(ple4, "mat")), "mat")
})

test_that("verify: runs the ruleset without error", {
  expect_no_error(verify(ple4))
})

test_that("append: joins two FLStocks in time", {
  head <- window(ple4, end=1990)
  tail <- window(ple4, start=1991)
  res <- append(head, tail)
  expect_equal(stock.n(res), stock.n(ple4))
  expect_equal(dims(res)$maxyear, 2017)
})

test_that("mohnMatrix needs FLStocks, and maxyears in sequence", {
  expect_error(mohnMatrix(ple4), "FLStocks")
})

test_that("survivors: numbers at age+1 in year+1 from stock.n and z", {
  res <- survivors(ple4)
  survs <- stock.n(ple4) * exp(-z(ple4))
  expect_equal(c(res[ac(2:9), ac(1958:2017)]), c(survs[ac(1:8), ac(1957:2016)]))
  expect_equal(c(res[10, ac(1958:2017)]),
    c(survs[9, ac(1957:2016)] + survs[10, ac(1957:2016)]))
  expect_true(all(is.na(res[1, ])))
})

test_that("production: returns a series for ssb and biomass", {
  expect_true(is(production(ple4, "ssb"), "FLQuant"))
  expect_true(is(production(ple4, "biomass"), "FLQuant"))
})

test_that("production: 'exploitable' series", {
  expect_true(is(production(ple4, "exploitable"), "FLQuant"))
})

test_that("qapply: applies a function to each FLQuant slot", {
  res <- qapply(ple4, function(x) x * 2)
  expect_validclass(res, "FLStock")
  expect_equal(stock.n(res), stock.n(ple4) * 2)
  expect_equal(catch(res), catch(ple4) * 2)
})

test_that("qapply: excluded slots are left unchanged", {
  res <- qapply(ple4, function(x) x * 0,
    exclude=c("catch", "landings", "discards", "stock"))
  expect_equal(c(stock.n(res)), rep(0, length(stock.n(res))))
  expect_equal(catch(res), catch(ple4))
})

test_that("qapply: returns a list of values when FUN is not an FLQuant", {
  res <- qapply(ple4, function(x) dim(x)[2], simplify=TRUE)
  expect_true(is.numeric(res))
  expect_equal(names(res)[1:2], c("catch", "catch.n"))
  expect_true(all(res == 61))
})

test_that("summary: prints the metrics", {
  expect_output(summary(ple4), "Metrics:")
})

test_that("acc: accumulates catch numbers over the fbar ages", {
  res <- acc(ple4)
  expect_equal(units(res), "z")
  expect_true(is(res, "FLQuant"))
})

test_that("ages: age as a numeric FLQuant with no units", {
  res <- ages(ple4)
  expect_equal(c(res[, 1]), as.numeric(1:10))
  expect_equal(units(res), "")
})

test_that("update: recomputes landings, discards, catch and stock", {
  res <- update(ple4, stock.n=stock.n(ple4) * 2)
  expect_equal(c(stock(res)), c(stock(ple4)) * 2, tolerance=1e-6)
  expect_equal(c(catch(res)), c(computeCatch(res)))
})

test_that("computeHarvest: F from catch and M, or harvest rate", {
  res <- computeHarvest(ple4)
  expect_equal(units(res), "f")
  expect_true(all(is.finite(c(res))))

  hr_ <- computeHarvest(ple4, units="hr")
  expect_equal(units(hr_), "hr")
  expect_equal(c(hr_), c(catch.n(ple4) / stock.n(ple4)), tolerance=1e-6)
})

test_that("recomputeHarvest: returns harvest with the same dimensions", {
  res <- recomputeHarvest(ple4)
  expect_equal(dim(res), dim(harvest(ple4)))
  expect_true(all(is.finite(c(res))))
})

test_that("leslie: builds a leslie matrix", {
  expect_true(is.array(leslie(ple4)))
})

test_that("setPlusGroup: changes the plus group and conserves stock numbers", {
  res <- setPlusGroup(ple4, 5)
  expect_equal(dims(res)$max, 5)
  expect_equal(unname(range(res, "plusgroup")), 5)
  expect_equal(c(quantSums(stock.n(res))), c(quantSums(stock.n(ple4))),
    tolerance=1e-6)
})

test_that("expandAgeFLStock: extends the age range", {
  res <- expandAgeFLStock(ple4, 12, keepPlusGroup=FALSE)
  expect_validclass(res, "FLStock")
  expect_equal(dims(res)$max, 12)
  expect_equal(dim(stock.n(res))[1], 12)
  expect_equal(c(stock.n(res)[ac(1:9), ac(2000)]), c(stock.n(ple4)[ac(1:9), ac(2000)]))
  expect_error(expandAgeFLStock(ple4, 5), "maxage not valid")
})

test_that("expandAgeFLStock: keeping the plus group", {
  res <- expandAgeFLStock(ple4, 12)
  expect_validclass(res, "FLStock")
  expect_equal(unname(range(res, "plusgroup")), 12)
})

test_that("wt_at_time: interpolates weights within a season", {
  x <- expand(stock.wt(ple4), season=1:4)
  for (s in 1:4) x[, , , s] <- s
  expect_equal(c(wt_at_time(x, time=0)), rep(1, 610))
  expect_equal(c(wt_at_time(x, time=0.125)), rep(1.5, 610))
  expect_equal(c(wt_at_time(x, time=0.25)), rep(2, 610))
  expect_error(wt_at_time(x, time=2))
})

test_that("ageopt: age with the largest weighted abundance", {
  res <- ageopt(ple4)
  expect_equal(units(res), "")
  expect_true(all(c(res) >= 1 & c(res) <= 10))
})

test_that("adjust: rebuilds stock numbers and catch from F and M", {
  res <- adjust(ple4)
  expect_validclass(res, "FLStock")
  expect_equal(dim(stock.n(res)), dim(stock.n(ple4)))
  expect_equal(c(catch(res)), c(computeCatch(res)))
})

test_that("ffwd: projects F to the target with a geomean stock-recruit model", {
  fbar_t <- FLQuant(0.3, dimnames=list(year=2010:2012, age="all", iter=1))
  sr <- predictModel(model="geomean", params=FLPar(a=1))
  res <- ffwd(ple4, sr=sr, fbar=fbar_t)
  expect_validclass(res, "FLStock")
  expect_equal(c(fbar(res)[, ac(2010:2012)]), rep(0.3, 3), tolerance=1e-6)
})


# }}}

# fwdWindow {{{

test_that("fwdWindow: returns the object unchanged when end is the last year", {
  expect_identical(fwdWindow(ple4, end=2017), ple4)
})

test_that("fwdWindow: extends the object to end and years are valid", {
  res <- fwdWindow(ple4, end=2020, nsq=3)
  expect_validclass(res, "FLStock")
  expect_equal(dims(res)$maxyear, 2020)
  expect_equal(dimnames(stock.n(res))$year, as.character(1957:2020))
})

test_that("fwdWindow: fun='mean' averages the last nsq years", {
  res <- fwdWindow(ple4, end=2020, nsq=3)
  fut <- ac(2018:2020)
  expect_equal(c(stock.wt(res)[, fut]),
    rep(c(yearMeans(stock.wt(ple4)[, ac(2015:2017)])), 3))
  expect_equal(c(m(res)[, fut]),
    rep(c(yearMeans(m(ple4)[, ac(2015:2017)])), 3))
})

test_that("fwdWindow: fun='geomean' is the geometric mean of the last nsq years", {
  res <- fwdWindow(ple4, end=2020, nsq=3, fun="geomean")
  expected <- exp(yearMeans(log(stock.wt(ple4)[, ac(2015:2017)])))
  expect_equal(c(stock.wt(res)[, ac(2018)]), c(expected), tolerance=1e-6)
})

test_that("fwdWindow: fun='sample' draws future values from observed years", {
  set.seed(1)
  res <- fwdWindow(ple4, end=2020, nsq=3, fun="sample")
  for (a in 1:10) {
    fut <- c(stock.wt(res)[a, ac(2018:2020)])
    obs <- c(stock.wt(ple4)[a, ac(2015:2017)])
    expect_true(all(fut %in% obs))
  }
})

test_that("fwdWindow: named fun applies to one slot, others use mean", {
  res <- fwdWindow(ple4, end=2020, nsq=3, fun=c(wt="geomean"))
  expected <- exp(yearMeans(log(stock.wt(ple4)[, ac(2015:2017)])))
  expect_equal(c(stock.wt(res)[, ac(2018)]), c(expected), tolerance=1e-6)
  expect_equal(c(m(res)[, ac(2018)]), c(yearMeans(m(ple4)[, ac(2015:2017)])))
})

test_that("fwdWindow: a single unnamed fun is used for all slots", {
  res <- fwdWindow(ple4, end=2020, nsq=3, fun=c(wt="sample", "geomean"))
  expected <- exp(yearMeans(log(m(ple4)[, ac(2015:2017)])))
  expect_equal(c(m(res)[, ac(2018)]), c(expected), tolerance=1e-6)
})

test_that("fwdWindow: nsq sets the number of years averaged", {
  res <- fwdWindow(ple4, end=2020, nsq=1)
  expect_equal(c(stock.wt(res)[, ac(2018)]), c(stock.wt(ple4)[, ac(2017)]))
})

test_that("fwdWindow: years as a length 1 number uses that many last years", {
  res <- fwdWindow(ple4, end=2020, nsq=3, years=list(wt=5))
  expect_equal(c(stock.wt(res)[, ac(2018)]),
    c(yearMeans(stock.wt(ple4)[, ac(2013:2017)])))
  expect_equal(c(m(res)[, ac(2018)]),
    c(yearMeans(m(ple4)[, ac(2015:2017)])))
})

test_that("fwdWindow: years as a vector uses those specific years", {
  res <- fwdWindow(ple4, end=2020, nsq=3, years=list(wt=2010:2012))
  expect_equal(c(stock.wt(res)[, ac(2018)]),
    c(yearMeans(stock.wt(ple4)[, ac(2010:2012)])))
})

test_that("fwdWindow: years option averages the requested years for each slot", {
  res <- fwdWindow(ple4, end=2020, nsq=3,
    years=list(wt=2010:2012, m=c(2000, 2005), mat=1,
      discards.ratio=1990:1992))
  fut <- ac(2018:2020)

  expect_equal(c(stock.wt(res)[, fut]),
    rep(c(yearMeans(stock.wt(ple4)[, ac(2010:2012)])), 3))
  expect_equal(c(m(res)[, fut]),
    rep(c(yearMeans(m(ple4)[, ac(c(2000, 2005))])), 3))
  expect_equal(c(mat(res)[, fut]), rep(c(mat(ple4)[, ac(2017)]), 3))
  ratio <- yearMeans(discards.n(ple4)[, ac(1990:1992)] /
    (catch.n(ple4)[, ac(1990:1992)] + 1e-16))
  expect_equal(c(discards.n(res)[, fut]), rep(c(ratio), 3))
})

test_that("fwdWindow: years can differ between slots (catch.sel)", {
  res <- fwdWindow(ple4, end=2020, nsq=3, years=c(wt=10, catch.sel=2))
  expect_equal(c(stock.wt(res)[, ac(2018)]),
    c(yearMeans(stock.wt(ple4)[, ac(2008:2017)])))
  sel <- harvest(ple4)[, ac(2016:2017)]
  sel <- yearMeans(sel) %/% apply(yearMeans(sel), 2:6, max)
  expect_equal(c(harvest(res)[, ac(2018)]), c(sel), tolerance=1e-6)
})

test_that("fwdWindow: future catch.wt equals computed from landings and discards", {
  res <- fwdWindow(ple4, end=2020, nsq=3)
  expect_equal(catch.wt(res)[, ac(2018:2020)],
    computeCatch(res, "wt")[, ac(2018:2020)])
})

test_that("fwdWindow: rescales harvest so the max over ages is 1 for future years", {
  res <- fwdWindow(ple4, end=2020, nsq=3)
  expect_equal(c(apply(harvest(res)[, ac(2018:2020)], 2:6, max)),
    rep(1, 3), tolerance=1e-6)
})

test_that("fwdWindow: iters are kept and sampling works with iters", {
  set.seed(2)
  res <- fwdWindow(ple4_iters, end=2020, nsq=3, fun="sample")
  expect_equal(dims(res)$iter, 10)
  expect_validclass(res, "FLStock")
})

test_that("fwdWindow: sampled values for each iter come from that iter's history", {
  set.seed(2)
  res <- fwdWindow(ple4_iters, end=2020, nsq=3, fun="sample")
  fut <- c(stock.wt(res)[1, ac(2018:2020), , , , 2])
  obs <- c(stock.wt(ple4_iters)[1, ac(2015:2017), , , , 2])
  expect_true(all(fut %in% obs))
})

test_that("fwdWindow: unknown fun gives an error", {
  expect_error(fwdWindow(ple4, end=2020, fun="median"))
})

# }}}
