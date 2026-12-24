#' @rdname MetComp
#' @param ... an prepare_data
#' @param X  Aufbereitete Daten aus prepare_data2
#'
#' @return list(stats, name, name.dif. met_A, met_B, groups)
#' @export
#'
#' @examples
#'
#'
#' #- Understanding Bland Altman analysis
#' #Davide Giavarina
#' #Biochemia medica 2015;25(2) 141-51
#' #http://dx.doi.org/10.11613/BM.2015.015
#'
#' # set.seed(0815)
#' DF<- data.frame(
#'   A=c(1, 5,10,20,50,40,50,60,70,80, 90,100,150,200,250,300,350,400,450,500,550,600,650,700,750,800,850,900, 950,1000),
#'   B=c(8,16,30,14,39,54,40,68,72,62,122, 80,181,259,275,380,320,434,479,587,626,648,738,766,793,851,871,957,1001, 980),
#'   group= sample(gl(2, 15, labels = c("Control", "Treat")))
#' )
#'
#' MetComp_BAP(~A+B, DF, caption = "Giavarina")
#'
#'
MetComp_BAP <-
  function(...,
           X = NULL,
           include.ci = TRUE,
           ci.level = .95,
           digits = 2,
           include.percent = FALSE) {
    if (is.null(X))
      # MetComp_BAP( ~a+b, data)
      # data |> MetComp_BAP( ~a+b)
      # data |> MetComp_BAP(a, b)
      X <- stp25tools2::prepare_data(...)
    
    X$data <- na.omit(X$data)
    
    ba.stats <- bland.altman.stats(
      X$data[X$measure.vars],
      X$data[X$group.vars],
      include.ci = include.ci,
      ci.level = ci.level,
      digits = digits
    )
    
    tmp.ccc <-
      DescTools::CCC(
        X$data[[X$measure.vars[1]]],
        X$data[[X$measure.vars[2]]],
        ci = "z-transform",
        conf.level = ci.level,
        na.rm = TRUE
      )
    r <- sprintf2(tmp.ccc$rho.c$est, digits = 2)
    r_ci <- sprintf2(c(tmp.ccc$rho.c$lwr.ci, tmp.ccc$rho.c$upr.ci), digits = 2)
    r_ci <- paste0("[",r_ci[1],", ",r_ci[2],"]")
    ccc <- paste0("CCC = ", r) 
    
    ba.stats$stat <- rbind(
      ba.stats$stat,
      data.frame(
        Parameter = "Concordance",
        Unit = r,
        CI = r_ci,
        SE = NA,
        Percent = NA)
    )
    
    if (!include.percent) ba.stats$stat <- ba.stats$stat[-5]
    ba.stats$name <-  paste(X$measure.vars[1:2], collapse = ", ")
    ba.stats$name.diff <-  paste(X$measure.vars[1:2], collapse = " - ")
    ba.stats$met_A <- X$measure.vars[1]
    ba.stats$met_B <- X$measure.vars[2]
    # Concordance Correlation Coefficient
    ba.stats$ccc <- ccc
    ba.stats$groups <- if (is.null(X$group.vars)) NULL else X$data[X$group.vars]
    
    ba.stats
  }



#-- Helper Bland Altman
bland.altman.stats <- function (dfr,
                                groups=NULL,
                                two = 1.96,
                                include.ci = TRUE,
                                ci.level = .95,
                                digits = 2) {
  based.on <- nrow(dfr)
  if (based.on < 2)
    warning("Warning in bland.altman.stats:less than 2 data pairs after deleting NAs.", call. = FALSE)
  if (ncol(dfr) > 2)
    warning("Warning in bland.altman.stats: Mehr als 2 Methoden.", call. = FALSE)
  
  diffs <- dfr[[1]] - dfr[[2]]
  means <-  rowMeans(dfr, na.rm = TRUE)
  diffs.percent <- diffs / means * 100
  diffs.percent[is.infinite(diffs.percent)] <- 0
  diffs.percent[is.na(diffs.percent)] <- 0
  critical.diff <- two * sd(diffs, na.rm = TRUE)
  mean.diffs <- mean(diffs, na.rm = TRUE)
  sd.diffs <- sd(diffs, na.rm = TRUE)
  lower.limit <- mean.diffs - critical.diff
  upper.limit <- mean.diffs + critical.diff
  lines <- c(
    lower.limit = lower.limit,
    mean.diffs = mean.diffs,
    upper.limit = upper.limit
  )
  t1 <- qt((1 - ci.level) / 2, df = based.on - 1)
  t2 <- qt((ci.level + 1) / 2, df = based.on - 1)

  se.ci <- sqrt(sd(diffs) ^ 2 * 3 / based.on)
  se.mean <- sd(diffs) / sqrt(based.on)
  CI.lines <- c(
    lower.limit.ci.lower = lower.limit + t1 * se.ci,
    lower.limit.ci.upper = lower.limit + t2 * se.ci,
    mean.diff.ci.lower = mean.diffs + t1 * se.mean,
    mean.diff.ci.upper = mean.diffs + t2 * se.mean,
    upper.limit.ci.lower = upper.limit +  t1 * se.ci,
    upper.limit.ci.upper = upper.limit +  t2 * se.ci
  )
  
  mean.percent <- mean(diffs.percent, na.rm = TRUE)
  ssd.percent <- sd(diffs.percent, na.rm = TRUE)
  critical.diff.percent <- two * ssd.percent
  se.ci.percent <- sqrt(ssd.percent ^ 2 * 3 / based.on)
  se.mean.percent <- ssd.percent / sqrt(based.on)
  lower.limit.percent = mean.percent - critical.diff.percent
  upper.limit.percent = ssd.percent + critical.diff.percent

  CI.lines.percent <-
    c(
      lower.limit.ci.lower = lower.limit.percent + t1 * se.ci.percent,
      lower.limit.ci.upper = lower.limit.percent + t2 * se.ci.percent,
      mean.diff.ci.lower = mean.percent + t1 * se.mean.percent,
      mean.diff.ci.upper = mean.percent + t2 * se.mean.percent,
      upper.limit.ci.lower = upper.limit.percent +  t1 * se.ci.percent,
      upper.limit.ci.upper = upper.limit.percent +  t2 * se.ci.percent
    )

  ci_format <- sprintf2(
    cbind(
      low = c(CI.lines[3], CI.lines[1], CI.lines[5]),
      up = c(CI.lines[4], CI.lines[2], CI.lines[6])), 
    digits = digits)

  stat <- data.frame(
    Parameter = c(
      "df (n-1)",
      "difference mean (d)",
      "standard deviation (s)",
      "critical.diff (1.96s)",
      "d-1.96s",
      "d+1.96s"),
    Unit = c(
      sprintf("%.0f", based.on - 1),
      sprintf2(c(mean.diffs,sd.diffs,critical.diff,lower.limit,upper.limit), digits)),
    CI = c(NA, ci_format[1], NA, NA, ci_format[2], ci_format[3]),
    SE = sprintf2(c(NA, se.mean, NA, NA, se.ci, se.ci), digits),
    Percent = c("", 
                sprintf2(c(mean.percent, ssd.percent, critical.diff.percent,
                           lower.limit.percent, upper.limit.percent), 1, "%")),
    stringsAsFactors = FALSE
  )
  
  if (!include.ci) stat <- stat[,-3]
  
  res <- list(
    lines = lines,
    CI.lines = CI.lines,
    lines.percent = c(
      mean.percent - critical.diff.percent,
      mean.percent,
      mean.percent + critical.diff.percent
    ),
    CI.lines.percent = CI.lines.percent,

    stat = stat,
    data = cbind(dfr,
                 means,
                 diffs,
                 diffs.percent = diffs.percent,
                 groups)

  )
  class(res) <- c("bland_altman")

  res
}


#' Helper Formatting  Digits
sprintf2 <- function(x, digits = 2, sufix = NULL) {
  f_sprintf <- function(x, digits)  {
    if (is.vector(x)) {
      sprintf("%.*f", digits, x)
    }
    else if (is.matrix(x))
      matrix(sprintf("%.*f", digits, x),
             nrow = nrow(x),
             dimnames = dimnames(x))
  }
  if (is.character(x))
    x
  else if (is.null(sufix))
    f_sprintf(x, digits)
  else
    paste0(f_sprintf(x, digits), sufix)
  
} 


# 
# set.seed(seed = 1234)
# method1 <- rnorm(n = 100, mean = 0, sd = 1)
# method2 <- method1 + runif(n = 100, min = 0, max = 1)
# dat<- data.frame(method1 = method1, method2 = method2)
# 
# 






#MetComp_BAP(~ method1 + method2, dat)  
# names(rslt)
# print(rslt)
# rslt$ccc
#plot(rslt)

