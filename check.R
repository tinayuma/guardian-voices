# Snapshot checks. These assume the 26 December export, not a recoded sample.
run_checks <- function() {
  origin <- getwd()
  temp <- tempfile("guardian-test-")
  on.exit({setwd(origin)}, add=TRUE)
  dir.create(temp)
  files <- c("analysis.R","guardian.csv")
  stopifnot(all(file.copy(files, file.path(temp,files))))
  setwd(temp)
  source("analysis.R", encoding = "UTF-8", local=TRUE)
  eq <- function(x,y) isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-7))
  stopifnot(identical(sections, c("Politics","Science")),
            eq(a$yes,c(22,17)), eq(a$no,c(9,13)), eq(a$indeterminate,c(19,20)),
            eq(ci$estimate,c(22/31,17/30)), eq(ci$lower,c(.5340767,.3919731)),
            eq(ci$upper,c(.8390419984,.7262251442)),
            eq(test$p_pearson, .24488195), eq(test$p_fisher,.29298417),
            test$min_expected > 5, eq(diff_ci,c(.1430107527,-.0942539056,.3603884126)),
            eq(sensitivity$gap_pp[2:5], c(10,8,-30,48)), sum(dat$total_sources)==334,
            sum(dat$female_count)==58, sum(dat$unknown_count)==124,
            sum(dat$unknown_count>0 & dat$female_count>0)==25,
            dat$female_quote[dat$article_id=="P035"]=="0")
  stopifnot(any(grepl("71.0%", readLines("results/summary.txt"), fixed=TRUE)),
            any(grepl("p = 0.245", readLines("results/summary.txt"), fixed=TRUE)))
  stopifnot(eq(test$chi_sq, 1.35226834), eq(test$cramers_v, .14889034),
            eq(coder_table$indeterminate, c(1,19,19)), eq(sources$total_sources,c(197,137)),
            all(file.exists(file.path("figures", c("01_section_rates.pdf", "02_all_articles.pdf")))))
  # Confirm the validator refuses partial rows, duplicates, and stale calculated values.
  must_fail <- function(broken) stopifnot(inherits(try(check_data(broken),silent=TRUE),"try-error"))
  x <- read_input("guardian.csv")
  for (field in c("article_id","url")) {
    z <- x
    z[[field]][1] <- z[[field]][2]
    must_fail(z)
  }
  for (v in c("", "-1", "1.2", "NA")) {
    z <- x
    z$female_count[1] <- v
    must_fail(z)
  }
  z <- x
  z$total_sources[1] <- "98"
  must_fail(z)
  z <- x
  z$female_quote[1] <- "1"
  must_fail(z)
  message("Snapshot and validation checks passed.")
}
run_checks()
