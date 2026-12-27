# The Guardian | Direct quotations in Politics and Science, June-November 2026
# Run from the project root with source("analysis.R"). Only standard R is used.
# Inputs are read as text first, so the literal NA outcome is not lost.
sections <- c("Politics", "Science")
counts <- c("female_count", "male_count", "other_count", "unknown_count")
cols <- c("article_id","date","url","category",counts,"total_sources",
          "female_quote","coder_id")
stop_if <- function(failed, message) if (isTRUE(failed)) stop(message, call. = FALSE)
read_input <- function(file) {
  z <- read.csv(file, colClasses = "character", na.strings = character(),
                fileEncoding = "UTF-8", check.names = FALSE, strip.white = TRUE)
  names(z)[1] <- sub("^\ufeff", "", names(z)[1])
  stop_if(!identical(cols,names(z)), "The input must use the eleven columns in guardian.csv, in order.")
  z <- z[, cols, drop = FALSE]
  z[] <- lapply(z, trimws)
  z
}
check_data <- function(x) {
  stop_if(anyNA(x) || any(!nzchar(as.matrix(x))), "Blank required field. Never replace it with zero.")
  ids <- sprintf("%s%03d", rep(c("P","S"), each = 50), rep(1:50, 2))
  stop_if(nrow(x) != 100 || !setequal(x$article_id, ids), "Check for missing or duplicate article IDs.")
  stop_if(anyDuplicated(sub("[?#].*$", "", x$url)) > 0, "Duplicate article URL.")
  stop_if(any(!x$coder_id %in% LETTERS[1:3]), "Invalid coder ID.")
  stop_if(any(!x$category %in% sections) ||
          any(substr(x$article_id,1,1) != substr(x$category,1,1)) ||
          any(!startsWith(x$url, paste0("https://www.theguardian.com/", tolower(x$category), "/"))),
          "Section, ID and URL must agree.")
  dates <- as.Date(x$date, format = "%Y-%m-%d")
  stop_if(anyNA(dates) || any(dates < as.Date("2026-06-01") | dates > as.Date("2026-11-30")),
          "Check London publication dates. Use YYYY-MM-DD.")
  for (field in c(counts,"total_sources")) {
    stop_if(any(!grepl("^[0-9]+$",x[[field]])), paste("Invalid nonnegative integer in",field))
    x[[field]] <- as.integer(x[[field]])
    stop_if(anyNA(x[[field]]), "Count outside supported range.")
  }
  total <- rowSums(x[counts])
  flag <- ifelse(x$female_count > 0, "1", ifelse(x$unknown_count > 0, "NA", "0"))
  bad <- x$article_id[total != x$total_sources | flag != x$female_quote]
  stop_if(length(bad)>0, paste("Reconcile derived fields before analysis for",paste(bad,collapse=", ")))
  x$total_sources <- total
  x$female_quote <- flag
  x$determinate <- flag != "NA"
  x[order(x$article_id), ]
}

# The parameters below refer to the probability for an article, not a source.
wilson <- function(y, n, level = 0.95) {
  stopifnot(all(n > 0), all(y >= 0 & y <= n))
  z <- qnorm((1 + level)/2)
  p <- y/n
  mid <- (p + z^2/(2*n))/(1 + z^2/n)
  half <- z * sqrt(p*(1-p)/n + z^2/(4*n^2))/(1 + z^2/n)
  data.frame(estimate=p, lower=pmax(0,mid-half), upper=pmin(1,mid+half))
}
# Newcombe (1998), method 10. Independent groups, no continuity correction.
difference_ci <- function(ci) {
  p <- ci$estimate
  gap <- p[1] - p[2]
  c(gap=gap,
    lower=gap - sqrt((p[1]-ci$lower[1])^2 + (ci$upper[2]-p[2])^2),
    upper=gap + sqrt((ci$upper[1]-p[1])^2 + (p[2]-ci$lower[2])^2))
}
tabulate_articles <- function(x) {
  y <- sum(x$female_quote == "1")
  n <- sum(x$female_quote == "0")
  u <- sum(x$female_quote == "NA")
  data.frame(sampled=nrow(x),yes=y,no=n,indeterminate=u,determinate=y+n)
}
# All plotted quantities come from the two section rows in the computed results.
draw_figures <- function(s, test) {
  ink <- "#192F42"
  muted <- "#4B6371"
  teal <- "#076D70"
  blue <- "#305383"
  grey <- "#B9CBD7"
  gold <- "#F2C56B"
  base <- function(index,title,subtitle) {
    par(mar=rep(0,4),xaxs="i",yaxs="i",family="sans",lend="butt")
    plot.new()
    plot.window(xlim=c(0,100),ylim=c(0,50))
    text(4,46,paste0("FIGURE ",index,"    /    THE GUARDIAN     +     JUNE TO NOVEMBER 2026"),
         adj=0,col=teal,font=2,cex=0.83)
    text(4,41.5,title,adj=0,font=2,cex=1.72,col=ink)
    text(4,37.9,subtitle,adj=0,cex=1.01,col=muted)
  }
  output <- function(stem,fun) {
    write_device <- function(kind) {
      if (kind=="pdf") pdf(file.path("figures",paste0(stem,".pdf")), width=10,height=5,
                            title=stem,pointsize=12,useDingbats=FALSE,family="Helvetica",bg="white")
      else png(file.path("figures",paste0(stem,".png")),width=10,height=5,
               units="in",res=300,pointsize=12,bg="white")
      on.exit(dev.off(),add=TRUE)
      fun()
    }
    write_device("pdf")
    if (capabilities("png")) write_device("png")
  }
  output("01_section_rates",function() {
    base("01","Articles that directly quote women or girls",
         "Only articles with a determinate outcome enter the comparison. Whiskers show 95% Wilson intervals.")
    x <- function(p) 20+54*p
    y <- c(27,16.7)
    for (v in seq(0,1,0.2)) {
      segments(x(v),12,x(v),32,col="#DDE6EB",lwd=0.9)
      text(x(v),9.7,sprintf("%.0f%%",100*v),col=muted,cex=.85)
    }
    for (i in 1:2) {
      text(4,y[i]+1.1,s$category[i],adj=0,col=ink,cex=1.13,font=2)
      text(4,y[i]-1.55,sprintf("%d of %d articles",s$yes[i],s$determinate[i]),adj=0,col=muted,cex=.85)
      rect(x(0),y[i]-2.28,x(s$estimate[i]),y[i]+2.28,border=NA,col=c(teal,blue)[i])
      ends <- x(c(s$lower[i],s$upper[i]))
      for(k in c(1,2)) {
        col <- c("white",ink)[k]
        segments(ends[k],y[i],x(s$estimate[i]),y[i],col=col,lwd=2.1)
        segments(ends[k],y[i]-.9,ends[k],y[i]+.9,col=col,lwd=2.1)
      }
      points(x(s$estimate[i]),y[i],pch=21,cex=1.2,bg="white",col=ink,lwd=1.4)
      text(78,y[i]+1.15,sprintf("%.1f%%",100*s$estimate[i]),adj=0,font=2,cex=1.36,col=ink)
      text(78,y[i]-1.65,sprintf("95%% CI  %.1f to %.1f%%",100*s$lower[i],100*s$upper[i]),
           adj=0,cex=.84,col=muted)
    }
    segments(4,6.5,96,6.5,col="#C9D6DF")
    text(4,3.5,sprintf("Politics minus Science    %+.1f percentage points    |    95%% CI  %+.1f to %+.1f points    |    %d indeterminate articles excluded",
       test$gap_pp,test$lower_pp,test$upper_pp,sum(s$indeterminate)),adj=0,col=ink,cex=.91)
  })
  output("02_all_articles",function() {
    base("02","How the full sample was classified",
      "Each bar includes every sampled article in its section. Labels give article counts and percentages.")
    pal <- c(teal,grey,gold)
    for (j in 1:3) {
      a <- c(20,44,70)[j]
      rect(a,31.7,a+1.8,33.5,border=NA,col=pal[j])
      text(a+2.65,32.6,c("Yes","No","Indeterminate")[j],adj=0,col=ink,cex=.97)
    }
    for (i in 1:2) {
      y <- c(25.2,15)[i]
      text(4,y+1.1,s$category[i],adj=0,col=ink,cex=1.13,font=2)
      text(4,y-1.55,sprintf("%d articles",s$sampled[i]),adj=0,col=muted,cex=.87)
      n <- unlist(s[i,c("yes","no","indeterminate")],use.names=FALSE)
      edges <- 20+76*c(0,cumsum(n))/sum(n)
      for (j in 1:3) {
        rect(edges[j],y-3.1,edges[j+1],y+3.1,col=pal[j],border="white",lwd=1.6)
        label <- if (n[j]/sum(n)>=.15) sprintf("%d  (%.0f%%)",n[j],100*n[j]/sum(n)) else as.character(n[j])
        if (n[j]>0) text(mean(edges[j:(j+1)]),y,label,col=if(j==1) "white" else ink,font=2,cex=1)
      }
    }
    segments(4,8.6,96,8.6,col="#C9D6DF")
    text(4,5.8,"Yes includes any article that quoted a woman or girl. No includes articles with no individual quotations.",adj=0,cex=.91,col=ink)
    text(4,3.15,"Indeterminate means no confirmed female source and insufficient gender evidence for at least one speaker.",adj=0,cex=.91,col=muted)
  })
}

# Regenerate the written results from the section counts and inferential tests.
write_summary <- function(s, test, src, coders, bounds) {
  p_text <- function(p) if (p < 0.001) "< .001" else sprintf("= %.3f",p)
  rates <- sprintf(
    "In %s, %d of %d determinate articles quoted at least one woman or girl (%.1f%%, 95%% Wilson CI %.1f%% to %.1f%%). The section had %d yes, %d no and %d indeterminate articles.",
    s$category, s$yes, s$determinate, 100*s$estimate, 100*s$lower, 100*s$upper,
    s$yes, s$no, s$indeterminate)
  tests <- sprintf("Pearson chi-square(%d, N = %d) = %.3f, p %s. Minimum expected count = %.2f. Cramer's V = %.3f. Two-sided Fisher exact test p %s.",
    test$df, test$n, test$chi_sq, p_text(test$p_pearson), test$min_expected,
    test$cramers_v, p_text(test$p_fisher))
  effect <- sprintf("The estimated difference (Politics minus Science) was %+.1f percentage points (95%% Newcombe CI %+.1f to %+.1f).",
                    test$gap_pp, test$lower_pp, test$upper_pp)
  p <- if (test$min_expected >= 5) test$p_pearson else test$p_fisher
  conclusion <- if (p < .05) {
    "The primary test gives evidence of a difference among determinate articles at the 5% level. The comparison cannot establish causation."
  } else {
    "The evidence is insufficient to conclude that the sections differ at the 5% level. This leaves open the possibility of a meaningful difference."
  }
  scenarios <- sprintf(
    "If all %d indeterminate articles were coded no, the gap would be %+.1f points. If all were coded yes, it would be %+.1f points. Allowing different outcomes by section gives bounds of %+.1f to %+.1f points. These scenarios describe how the missing outcomes could affect the result.",
    sum(s$indeterminate), bounds$gap_pp[2], bounds$gap_pp[3], bounds$gap_pp[4], bounds$gap_pp[5])
  total <- sum(src$total_sources)
  source_line <- sprintf(
    "Among %d directly quoted person-article records, %d (%.1f%%) were coded female, %d male, %d other and %d unknown. Each person counts once within an article and can recur in another article.",
    total, sum(src$female_count), 100*sum(src$female_count)/total,
    sum(src$male_count), sum(src$other_count), sum(src$unknown_count))
  caution <- sprintf("Coder %s covered %d Politics and %d Science articles. Indeterminate outcomes accounted for %d of %d (%.1f%%).",
    coders$coder_id,coders$politics,coders$science,coders$indeterminate,coders$sampled,100*coders$na_rate)
  writeLines(c("THE GUARDIAN  |  POLITICS AND SCIENCE  |  JUNE TO NOVEMBER 2026",
    "", "RQ1  How often did an article directly quote at least one woman or girl?",
    rates, "", "RQ2  Did the proportions differ between sections?",
    effect, paste("Primary test  ",test$primary),tests,conclusion,
    "", "Sensitivity to indeterminate outcomes",scenarios,
    "", "Source counts",source_line,
    "", "Coding coverage",caution,
    "Each article has one final code. These data alone cannot measure agreement between coders. Interpret the intervals assuming independent articles and consider possible coding differences and recurring stories."),
    "results/summary.txt")
}

# Run the analysis and export the computed tables, figures and text.
dir.create("results",showWarnings=FALSE)
dir.create("figures",showWarnings=FALSE)
export <- function(tbl, name) write.csv(tbl,file.path("results",paste0(name,".csv")),
                                       row.names=FALSE,na="NA",fileEncoding="UTF-8")
input <- "guardian.csv"
raw <- read_input(input)
dat <- check_data(raw)
row_map <- match(dat$article_id, raw$article_id)
mismatch <- as.integer(raw$total_sources[row_map]) != dat$total_sources |
            raw$female_quote[row_map] != dat$female_quote
by_section <- lapply(sections, function(section) dat[dat$category==section,])
a <- data.frame(category=sections, do.call(rbind,lapply(by_section,tabulate_articles)))
stopifnot(all(a$sampled==50), all(a$determinate>0))
ci <- wilson(a$yes,a$determinate)
summary_table <- cbind(a,ci, minimum=a$yes/a$sampled, maximum=(a$yes+a$indeterminate)/a$sampled)
diff_ci <- difference_ci(ci)
observed <- as.matrix(a[c("yes","no")])
rownames(observed) <- sections
stop_if(any(colSums(observed)==0),"Cannot compare sections with a constant determinate outcome.")
pearson <- suppressWarnings(chisq.test(observed, correct=FALSE))
exact <- fisher.test(observed, alternative="two.sided")
valid_chi <- min(pearson$expected) >= 5
primary <- if (valid_chi) "Pearson (uncorrected)" else "Fisher (two-sided)"
test <- data.frame(n=sum(observed),primary=primary,chi_sq=unname(pearson$statistic),
  df=unname(pearson$parameter),min_expected=min(pearson$expected),
  p_pearson=pearson$p.value,p_fisher=exact$p.value,
  cramers_v=sqrt(unname(pearson$statistic)/sum(observed)),
  gap_pp=100*diff_ci[["gap"]],lower_pp=100*diff_ci[["lower"]],upper_pp=100*diff_ci[["upper"]])
# Bounds use all 50 articles per section. They are scenarios, not confidence limits.
sensitivity <- data.frame(scenario=c("Determinate only","All NA as no","All NA as yes",
    "Politics NA no, Science NA yes","Politics NA yes, Science NA no"),
  politics=c(ci$estimate[1], summary_table$minimum[1], summary_table$maximum[1],
             summary_table$minimum[1], summary_table$maximum[1]),
  science=c(ci$estimate[2], summary_table$minimum[2], summary_table$maximum[2],
             summary_table$maximum[2], summary_table$minimum[2]))
sensitivity$gap_pp <- 100*(sensitivity$politics-sensitivity$science)
# A named person is counted at most once in each article, but can recur across stories.
sources <- data.frame(category=sections,
  do.call(rbind,lapply(by_section,function(g) colSums(g[c(counts,"total_sources")]))))
sources$fraction_female <- sources$female_count/sources$total_sources
sources$fraction_unknown <- sources$unknown_count/sources$total_sources
coder_table <- do.call(rbind, lapply(split(dat,dat$coder_id),function(g) {
  data.frame(coder_id=g$coder_id[1], politics=sum(g$category=="Politics"),
    science=sum(g$category=="Science"),tabulate_articles(g),na_rate=mean(!g$determinate))
}))
coder_section <- do.call(rbind, lapply(split(dat, list(dat$coder_id,dat$category),drop=TRUE),
  function(g) data.frame(coder_id=g$coder_id[1],category=g$category[1],tabulate_articles(g))))
checks <- data.frame(check=c("Records","Unique IDs","Unique URLs","Blank required counts",
  "Derived mismatches","No directly quoted individuals","Any unknown source",
  "Female confirmed and unknown present","Indeterminate articles"),
  records=c(nrow(dat),length(unique(dat$article_id)),length(unique(dat$url)),sum(is.na(dat[counts])),
  sum(mismatch),sum(dat$total_sources==0),sum(dat$unknown_count>0),
  sum(dat$female_count>0 & dat$unknown_count>0),sum(!dat$determinate)))
stopifnot(sum(a$sampled)==nrow(dat),all(a$sampled==a$determinate+a$indeterminate),
          sum(sources$total_sources)==sum(as.matrix(dat[counts])),
          all(sources$total_sources==rowSums(sources[counts])))
export(dat,"articles")
export(summary_table,"article_rates")
export(data.frame(category=sections,observed,expected_yes=pearson$expected[,1],
                  expected_no=pearson$expected[,2]),"contingency")
export(test,"tests")
export(sensitivity,"sensitivity")
export(sources,"sources")
export(coder_table,"coders")
export(coder_section,"coder_sections")
export(checks,"audit")
writeLines(c(R.version.string, paste("Platform", R.version$platform),
             paste("Base packages", paste(sessionInfo()$basePkgs, collapse=", "))),
           "results/sessionInfo.txt")

draw_figures(summary_table,test)

write_summary(summary_table,test,sources,coder_table,sensitivity)
print(summary_table,digits=5,row.names=FALSE)
print(test,digits=5,row.names=FALSE)
print(sensitivity,digits=5,row.names=FALSE)
message("Done. Results and figures are in the project folders.")
