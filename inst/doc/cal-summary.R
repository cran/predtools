## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", R.options = list(digits = 4))
code <- readLines(system.file("examples", "cal-summary.R", package = "predtools", mustWork = TRUE))
starts <- grep("^# ", code)
knitr::read_chunk(lines = code, from = starts, from.offset = 1L,
                  labels = chartr(" ", "-", substring(code[starts], 3L)))

## ----Fit-the-mortality-model--------------------------------------------------
library(predtools)
set.seed(2026)
rows <- sample.int(nrow(gusto))
development <- gusto[rows[1:500], ]
validation <- gusto[rows[501:1500], ]
risk_model <- glm(day30 ~ age + sho + hig + dia + hyp + hrt + sex,
                  data = development, family = binomial())
validation$risk <- predict(risk_model, newdata = validation, type = "response")

## ----Fit-the-calibration-curve------------------------------------------------
curve <- glm(day30 ~ splines::ns(qlogis(risk), df = 3),
             data = validation, family = binomial())
fit <- predict(curve, type = "response", se.fit = TRUE)
ehat <- fit$fit - validation$risk
se <- fit$se.fit

## ----Default-ICI--------------------------------------------------------------
cal_summary(ehat, se)

## ----extract------------------------------------------------------------------
result <- cal_summary(ehat, se)
result$estimate
result$raw

## ----Pass-the-fitted-curve----------------------------------------------------
cal_summary(curve = curve)  # same as above

## ----Use-a-loess-curve--------------------------------------------------------
smooth <- loess(day30 ~ risk, data = validation)
cal_summary(curve = smooth)

## ----p-required, error = TRUE-------------------------------------------------
try({
validation$lp <- qlogis(validation$risk)
curve_lp <- glm(day30 ~ splines::ns(lp, df = 3), data = validation,
                family = binomial())
cal_summary(curve = curve_lp)
cal_summary(curve = curve_lp, p = validation$risk)
})

## ----pmcalibration, eval = FALSE----------------------------------------------
# library(pmcalibration)
# pmc <- pmcalibration(y = validation$day30, p = validation$risk,
#                      ci = "pw", eval = validation$risk)
# cal_summary(curve = pmc, q = c(0.5, 0.9))

