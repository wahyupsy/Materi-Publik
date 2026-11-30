@echo off
setlocal
TITLE Menjalankan Aplikasi Shiny
chcp 65001 >nul
REM ==========================================================
REM 1. PENGATURAN FOLDER
REM ==========================================================
SET "APP_DIR=%~dp0"
SET "RSCRIPT_PATH="
cd /d "%APP_DIR%"
REM ==========================================================
REM 2. NAMA FILE R
REM ==========================================================
SET "NAMA_FILE="
SET /P "NAMA_FILE=Masukkan nama file R (tanpa .R): "
IF "%NAMA_FILE%"=="" SET "NAMA_FILE=kode_app"
IF /I "%NAMA_FILE:~-2%"==".R" SET "NAMA_FILE=%NAMA_FILE:~0,-2%"
SET "APP_FILE=%APP_DIR%%NAMA_FILE%.R"
REM ==========================================================
REM 3. CEK FILE
REM ==========================================================
SET "BUAT_FILE=0"
IF NOT EXIST "%APP_FILE%" SET "BUAT_FILE=1"
IF EXIST "%APP_FILE%" (
    echo File %NAMA_FILE%.R sudah tersedia.
    CHOICE /C YN /M "Replace file dengan kode dari batch"
    IF ERRORLEVEL 2 (SET "BUAT_FILE=0") ELSE (SET "BUAT_FILE=1")
)
REM ==========================================================
REM 4. CARI R PORTABLE
REM ==========================================================
SET "RSCRIPT_PATH=C:\Program Files\R\R-4.5.1\bin\Rscript.exe"
IF EXIST "%RSCRIPT_PATH%" GOTO :FOUND

IF EXIST "%APP_DIR%R-portable\bin\Rscript.exe" (
    SET "RSCRIPT_PATH=%APP_DIR%R-portable\bin\Rscript.exe"
    GOTO :FOUND
)
IF EXIST "%APP_DIR%R-portable\bin\x64\Rscript.exe" (
    SET "RSCRIPT_PATH=%APP_DIR%R-portable\bin\x64\Rscript.exe"
    GOTO :FOUND
)
REM ==========================================================
REM 5. CARI INSTALASI R DI PROGRAM FILES
REM ==========================================================
FOR /F "delims=" %%D IN ('dir /b /ad /o-n "C:\Program Files\R\R-*" 2^>nul') DO (
    IF EXIST "C:\Program Files\R\%%D\bin\Rscript.exe" (
        SET "RSCRIPT_PATH=C:\Program Files\R\%%D\bin\Rscript.exe"
        GOTO :FOUND
    )
    IF EXIST "C:\Program Files\R\%%D\bin\x64\Rscript.exe" (
        SET "RSCRIPT_PATH=C:\Program Files\R\%%D\bin\x64\Rscript.exe"
        GOTO :FOUND
    )
)
REM ==========================================================
REM 6. CARI R DARI PATH
REM ==========================================================
FOR %%X IN (Rscript.exe) DO SET "RSCRIPT_PATH=%%~$PATH:X"
:FOUND
IF "%RSCRIPT_PATH%"=="" (
    echo [ERROR] Rscript.exe tidak ditemukan.
    pause
    exit /b 1
)
REM ==========================================================
REM 7. INFORMASI ENVIRONMENT
REM ==========================================================
echo.
echo ==========================================
echo ENVIRONMENT R
echo ==========================================
echo Rscript : %RSCRIPT_PATH%
echo Folder  : %APP_DIR%
echo File    : %APP_FILE%
"%RSCRIPT_PATH%" -e "print(R.version.string); print(R.home()); print(.libPaths()); print(getwd())"
echo ==========================================
REM ==========================================================
REM 8. EKSTRAK KODE R
REM ==========================================================
IF "%BUAT_FILE%"=="1" (
    SET "BAT_SOURCE=%~f0"
    powershell -NoProfile -Command "$l=[IO.File]::ReadAllLines($env:BAT_SOURCE,[Text.Encoding]::UTF8); $i=[Array]::IndexOf($l,'#RCODE_START'); if($i -lt 0){exit 1}; $r=@($l | Select-Object -Skip ($i+1)); if($r.Count -eq 0){exit 1}; [IO.File]::WriteAllLines($env:APP_FILE,[string[]]$r,(New-Object Text.UTF8Encoding $false))"
    IF ERRORLEVEL 1 (
        echo [ERROR] Gagal mengekstrak kode R.
        pause
        exit /b 1
    )
)
IF NOT EXIST "%APP_FILE%" (
    echo [ERROR] File R tidak ditemukan.
    pause
    exit /b 1
)
REM ==========================================================
REM 9. JALANKAN SHINY
REM ==========================================================
echo Memeriksa sintaks R...
"%RSCRIPT_PATH%" -e "invisible(parse(file=Sys.getenv('APP_FILE'),encoding='UTF-8')); cat('Sintaks R valid.\n')"
IF ERRORLEVEL 1 (
    echo [ERROR] Sintaks R tidak valid.
    pause
    exit /b 1
)
echo Menjalankan aplikasi Shiny...
echo Jangan tutup jendela ini selama aplikasi digunakan.
"%RSCRIPT_PATH%" -e "options(repos=c(CRAN='https://cloud.r-project.org'),timeout=600); f <- Sys.getenv('APP_FILE'); setwd(dirname(f)); app <- source(f,local=new.env(parent=globalenv()),encoding='UTF-8')$value; shiny::runApp(app,host='127.0.0.1',port=4321,launch.browser=TRUE)"
REM ==========================================================
REM 10. TAMPILKAN ERROR JIKA ADA
REM ==========================================================
echo.
SET "APP_EXIT=%ERRORLEVEL%"
echo Aplikasi berhenti. Exit code: %APP_EXIT%
pause
exit /b %APP_EXIT%
#RCODE_START


# ============================================================
# TEST ASSEMBLY, IRT, SCORE CONVERSION & REPORTING
# ============================================================
# 1. Automatic Test Assembly
# 2. Manual Test Assembly (Live Selection)
# 3. Score Conversion and Scaling
# 4. Laporan Markdown, HTML dan Word
#
# Dichotomous: Rasch, 2PL, 3PL
# Polytomous : PCM, GPCM, GRM
# ============================================================

# ============================================================
# 1. PACKAGES
# ============================================================

packages <- c(
  "shiny",
  "shinydashboard",
  "DT",
  "xxIRT",
  "ggplot2",
  "dplyr",
  "tidyr",
  "readxl",
  "knitr",
  "rmarkdown",
  "markdown",
  "officer",
  "htmltools"
)

missing_packages <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    dependencies = TRUE
  )
}

library(shiny)
library(shinydashboard)
library(DT)
library(xxIRT)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(knitr)
library(rmarkdown)
library(officer)

options(shiny.maxRequestSize = 100 * 1024^2)

# ============================================================
# 2. GLOBAL SETTINGS
# ============================================================

scale_choices <- c(
  "IQ Metric (100, 15)" = "IQ",
  "CEEB (500, 100)" = "CEEB",
  "T-Score (50, 10)" = "T-score",
  "Z-Score (0, 1)" = "Z-score",
  "Standard Score (100, 10)" = "Standard",
  "Scaled Score (10, 3)" = "Scaled",
  "Stanine (1-9)" = "Stanine",
  "Sten (1-10)" = "Sten",
  "Percentile" = "Percentile",
  "Custom Scale" = "Custom"
)

form_dash <- c(
  "solid",
  "dashed",
  "dotdash",
  "longdash",
  "twodash",
  "dotted"
)

# ============================================================
# 3. SIMULASI BANK SOAL
# ============================================================

simulate_pool <- function(
    nitems = 300,
    model = "Rasch",
    ncat = 5,
    ncontent = 3,
    seed = 123
) {

  set.seed(seed)

  pool <- data.frame(

    id = sprintf(
      "I%04d",
      seq_len(nitems)
    ),

    a = rlnorm(
      nitems,
      log(1.2),
      0.25
    ),

    b = rnorm(
      nitems,
      0,
      1
    ),

    c = rep(0, nitems),

    content = sample(
      LETTERS[seq_len(ncontent)],
      nitems,
      replace = TRUE
    ),

    time = round(
      rlnorm(nitems, log(60), 0.2)
    ),

    group = ceiling(
      seq_len(nitems) / 3
    )
  )

  # ----------------------------------------------------------
  # DIKOTOMUS
  # ----------------------------------------------------------

  if (model == "Rasch") {
    pool$a <- 1
    pool$c <- 0
  }

  if (model == "2PL") {
    pool$c <- 0
  }

  if (model == "3PL") {
    pool$c <- runif(
      nitems,
      0.10,
      0.25
    )
  }

  # ----------------------------------------------------------
  # POLITOMUS
  # ----------------------------------------------------------

  if (model %in% c("PCM", "GPCM", "GRM")) {

    pool$c <- 0

    if (model == "PCM") {
      pool$a <- 1
    }

    steps <- ncat - 1

    offsets <- seq(
      -1.5,
      1.5,
      length.out = steps
    )

    for (i in seq_len(steps)) {

      pool[[paste0("b", i)]] <-

        pool$b +

        offsets[i] +

        rnorm(nitems, 0, 0.20)
    }

    # GRM membutuhkan threshold terurut

    if (model == "GRM") {

      step_names <- paste0(
        "b",
        seq_len(steps)
      )

      mat <- as.matrix(
        pool[, step_names, drop = FALSE]
      )

      mat <- t(
        apply(mat, 1, sort)
      )

      pool[, step_names] <- mat
    }

    pool$b <- rowMeans(
      pool[, paste0("b", seq_len(steps)),
           drop = FALSE]
    )
  }

  pool
}

# ============================================================
# 4. VALIDASI BANK SOAL
# ============================================================

validate_pool <- function(
    pool,
    model
) {

  pool <- as.data.frame(pool)

  names(pool) <- tolower(
    trimws(names(pool))
  )

  if (nrow(pool) == 0) {
    stop("Bank soal kosong.")
  }

  if (anyDuplicated(names(pool))) {
    stop("Nama kolom duplikat.")
  }

  n <- nrow(pool)

  if (!"id" %in% names(pool)) {

    pool$id <- sprintf(
      "I%04d",
      seq_len(n)
    )
  }

  pool$id <- trimws(
    as.character(pool$id)
  )

  if (
    anyNA(pool$id) ||
    any(pool$id == "") ||
    anyDuplicated(pool$id)
  ) {
    stop("ID butir harus unik dan tidak kosong.")
  }

  # Parameter A

  if (!"a" %in% names(pool)) {

    if (model %in% c("Rasch", "PCM")) {
      pool$a <- 1
    } else {
      stop("Kolom a wajib tersedia.")
    }
  }

  pool$a <- suppressWarnings(
    as.numeric(as.character(pool$a))
  )

  if (model %in% c("Rasch", "PCM")) {
    pool$a <- 1
  }

  if (
    any(!is.finite(pool$a)) ||
    any(pool$a <= 0)
  ) {
    stop("Parameter a harus positif.")
  }

  if (!"c" %in% names(pool)) {
    pool$c <- 0
  }

  pool$c <- suppressWarnings(
    as.numeric(as.character(pool$c))
  )

  if (model != "3PL") {
    pool$c <- 0
  }

  if (
    any(!is.finite(pool$c)) ||
    any(pool$c < 0 | pool$c >= 1)
  ) {
    stop("Parameter c tidak valid.")
  }

  # ----------------------------------------------------------
  # PARAMETER DIKOTOMUS
  # ----------------------------------------------------------

  if (model %in% c("Rasch", "2PL", "3PL")) {

    if (!"b" %in% names(pool)) {
      stop("Kolom b tidak ditemukan.")
    }

    pool$b <- suppressWarnings(
      as.numeric(as.character(pool$b))
    )

    if (any(!is.finite(pool$b))) {
      stop("Parameter b tidak valid.")
    }

    pool$max_score <- 1
  }

  # ----------------------------------------------------------
  # PARAMETER POLITOMUS
  # ----------------------------------------------------------

# ----------------------------------------------------------
# PARAMETER POLITOMUS
# ----------------------------------------------------------

if (model %in% c("PCM", "GPCM", "GRM")) {

  step_names <- grep(
    "^b[0-9]+$",
    names(pool),
    value = TRUE
  )

  if (length(step_names) == 0) {
    stop(
      "Data politomus memerlukan kolom b1, b2, b3, dan seterusnya."
    )
  }

  step_names <- step_names[
    order(
      as.numeric(
        sub("^b", "", step_names)
      )
    )
  ]

  step_index <- as.numeric(
    sub("^b", "", step_names)
  )

  if (!all(step_index == seq_along(step_index))) {
    stop("Kolom step harus berurutan mulai dari b1.")
  }

  for (v in step_names) {

    original <- pool[[v]]

    converted <- suppressWarnings(
      as.numeric(as.character(original))
    )

    invalid <- !is.na(original) &
      trimws(as.character(original)) != "" &
      !is.finite(converted)

    if (any(invalid)) {
      stop(paste("Parameter tidak valid:", v))
    }

    pool[[v]] <- converted
  }

  mat <- as.matrix(
    pool[, step_names, drop = FALSE]
  )

  max_score <- rowSums(
    is.finite(mat)
  )

  if (any(max_score < 1)) {
    stop("Setiap butir memerlukan minimal satu step.")
  }

  for (i in seq_len(n)) {

    valid <- which(
      is.finite(mat[i, ])
    )

    valid <- unname(valid)

    if (length(valid) == 0) {
      stop(
        paste(
          "Tidak ada parameter step pada butir",
          pool$id[i]
        )
      )
    }

    if (!all(valid == seq_along(valid))) {
      stop(
        paste(
          "Step kosong di tengah pada butir",
          pool$id[i]
        )
      )
    }

    if (model == "GRM") {

      step_i <- mat[i, valid]

      if (any(diff(step_i) <= 0)) {

        stop(
          paste(
            "Threshold GRM harus meningkat:",
            pool$id[i]
          )
        )
      }
    }
  }

  pool$b <- rowMeans(
    mat,
    na.rm = TRUE
  )

  pool$max_score <- max_score
}

  # ----------------------------------------------------------
  # METADATA
  # ----------------------------------------------------------

  if (!"content" %in% names(pool)) {
    pool$content <- "Umum"
  }

  pool$content <- as.character(
    pool$content
  )

  pool$content[
    is.na(pool$content) |
      trimws(pool$content) == ""
  ] <- "Umum"

  if (!"time" %in% names(pool)) {
    pool$time <- NA_real_
  }

  pool$time <- suppressWarnings(
    as.numeric(as.character(pool$time))
  )

  if (any(pool$time < 0, na.rm = TRUE)) {
    stop("Durasi tidak boleh negatif.")
  }

  if (!"group" %in% names(pool)) {
    pool$group <- seq_len(n)
  }

  if (anyNA(pool$group)) {
    stop("Group tidak boleh kosong.")
  }

  pool$group <- as.integer(
    factor(pool$group)
  )

  pool$model <- model

  step_names <- grep(
    "^b[0-9]+$",
    names(pool),
    value = TRUE
  )

  step_names <- step_names[
    order(
      as.numeric(
        sub("^b", "", step_names)
      )
    )
  ]

  if (model %in% c("Rasch", "2PL", "3PL")) {
    step_names <- character(0)
  }

  pool <- pool[, c(
    "id",
    "model",
    "a",
    "b",
    "c",
    step_names,
    "max_score",
    "content",
    "time",
    "group"
  ), drop = FALSE]

  rownames(pool) <- NULL

  pool
}

# ============================================================
# 5. ITEM CATEGORY PROBABILITY
# ============================================================

get_steps <- function(item) {

  nm <- grep(
    "^b[0-9]+$",
    names(item),
    value = TRUE
  )

  nm <- nm[
    order(
      as.numeric(
        sub("^b", "", nm)
      )
    )
  ]

  steps <- as.numeric(
    unlist(item[, nm, drop = FALSE])
  )

  steps[is.finite(steps)]
}

item_probability <- function(
    theta,
    item,
    D = 1
) {

  model <- as.character(
    item$model[1]
  )

  a <- item$a[1]

  b <- item$b[1]

  c <- item$c[1]

  # ----------------------------------------------------------
  # RASCH / 2PL / 3PL
  # ----------------------------------------------------------

  if (model %in% c("Rasch", "2PL", "3PL")) {

    p <- c + (1 - c) *
      plogis(
        D * a * (theta - b)
      )

    return(
      c(1 - p, p)
    )
  }

  steps <- get_steps(item)

  # ----------------------------------------------------------
  # PCM / GPCM
  # ----------------------------------------------------------

  if (model %in% c("PCM", "GPCM")) {

    eta <- c(

      0,

      cumsum(
        D * a * (theta - steps)
      )
    )

    # Softmax stabil

    eta <- eta - max(eta)

    p <- exp(eta)

    return(
      p / sum(p)
    )
  }

  # ----------------------------------------------------------
  # GRADED RESPONSE MODEL
  # ----------------------------------------------------------

  if (model == "GRM") {

    cumulative <- plogis(
      D * a * (theta - steps)
    )

    p <- -diff(
      c(1, cumulative, 0)
    )

    p <- pmax(p, 0)

    return(
      p / sum(p)
    )
  }

  stop("Model tidak tersedia.")
}

# ============================================================
# 6. ITEM INFORMATION FUNCTION
# ============================================================

item_information <- function(
    theta,
    item,
    D = 1
) {

  model <- item$model[1]

  a <- item$a[1]

  b <- item$b[1]

  c <- item$c[1]

  # ----------------------------------------------------------
  # INFORMASI DIKOTOMUS
  # ----------------------------------------------------------

  if (model %in% c("Rasch", "2PL", "3PL")) {

    L <- plogis(
      D * a * (theta - b)
    )

    P <- c + (1 - c) * L

    derivative <- D * a *
      (1 - c) * L * (1 - L)

    denominator <- P * (1 - P)

    if (denominator <= 0) {
      return(0)
    }

    return(
      derivative^2 / denominator
    )
  }

  # ----------------------------------------------------------
  # INFORMASI PCM / GPCM
  # I(theta) = a^2 Var(X | theta)
  # ----------------------------------------------------------

  if (model %in% c("PCM", "GPCM")) {

    p <- item_probability(
      theta,
      item,
      D
    )

    k <- seq_along(p) - 1

    mu <- sum(k * p)

    variance <- sum(
      p * (k - mu)^2
    )

    return(
      (D * a)^2 * variance
    )
  }

  # ----------------------------------------------------------
  # INFORMASI GRM
  # ----------------------------------------------------------

  if (model == "GRM") {

    steps <- get_steps(item)

    cumulative <- plogis(
      D * a * (theta - steps)
    )

    derivative <- D * a *
      cumulative * (1 - cumulative)

    p <- -diff(
      c(1, cumulative, 0)
    )

    dp <- -diff(
      c(0, derivative, 0)
    )

    valid <- p > 1e-15

    return(
      sum(
        dp[valid]^2 / p[valid]
      )
    )
  }

  stop("Model tidak tersedia.")
}

# ============================================================
# 7. TIF DAN SEM
# ============================================================

calculate_tif <- function(
    items,
    theta = seq(-4, 4, 0.05),
    form_name = "Form 1"
) {

  if (nrow(items) == 0) {

    return(data.frame(
      Theta = theta,
      TIF = rep(0, length(theta)),
      SEM = rep(NA_real_, length(theta)),
      Form = form_name
    ))
  }

  tif <- vapply(

    theta,

    function(th) {

      sum(

        vapply(

          seq_len(nrow(items)),

          function(j) {

            item_information(
              th,
              items[j, , drop = FALSE]
            )
          },

          numeric(1)
        )
      )
    },

    numeric(1)
  )

  sem <- rep(
    NA_real_,
    length(tif)
  )

  valid <- is.finite(tif) & tif > 0

  sem[valid] <- 1 / sqrt(
    tif[valid]
  )

  data.frame(
    Theta = theta,
    TIF = tif,
    SEM = sem,
    Form = form_name
  )
}

# ============================================================
# 8. TEST CHARACTERISTIC CURVE
# ============================================================

expected_item_score <- function(
    theta,
    item
) {

  p <- item_probability(
    theta,
    item
  )

  sum(
    (seq_along(p) - 1) * p
  )
}

expected_test_score <- function(
    theta,
    items
) {

  sum(

    vapply(

      seq_len(nrow(items)),

      function(j) {

        expected_item_score(
          theta,
          items[j, , drop = FALSE]
        )
      },

      numeric(1)
    )
  )
}

calculate_tcc <- function(
    items,
    theta,
    form_name = "Form 1"
) {

  data.frame(

    Theta = theta,

    Expected_Score = vapply(

      theta,

      function(th) {
        expected_test_score(
          th,
          items
        )
      },

      numeric(1)
    ),

    Form = form_name
  )
}

# ============================================================
# 9. STATISTIK FORM
# ============================================================

summarize_form <- function(
    items,
    form_name = "Form 1"
) {

  n <- nrow(items)

  if (n == 0) {

    return(data.frame(
      Form = form_name,
      N_Items = 0,
      Max_Score = 0,
      Mean_A = NA_real_,
      SD_A = NA_real_,
      Mean_B = NA_real_,
      SD_B = NA_real_,
      Mean_C = NA_real_,
      Min_B = NA_real_,
      Max_B = NA_real_,
      Total_Minutes = NA_real_,
      TIF_0 = 0,
      SEM_0 = NA_real_,
      Max_TIF = NA_real_,
      Theta_Max_TIF = NA_real_
    ))
  }

  info0 <- calculate_tif(
    items,
    theta = 0
  )

  info_all <- calculate_tif(
    items,
    theta = seq(-6, 6, 0.05)
  )

  imax <- which.max(
    info_all$TIF
  )

  data.frame(

    Form = form_name,

    N_Items = n,

    Max_Score = sum(
      items$max_score
    ),

    Mean_A = mean(items$a),

    SD_A = sd(items$a),

    Mean_B = mean(items$b),

    SD_B = sd(items$b),

    Mean_C = mean(items$c),

    Min_B = min(items$b),

    Max_B = max(items$b),

    Total_Minutes = if (
      all(is.finite(items$time))
    ) {
      sum(items$time) / 60
    } else {
      NA_real_
    },

    TIF_0 = info0$TIF[1],

    SEM_0 = info0$SEM[1],

    Max_TIF = info_all$TIF[imax],

    Theta_Max_TIF = info_all$Theta[imax]
  )
}

# ============================================================
# 10. DISTRIBUSI SKOR MENTAH
# GENERALIZED CONVOLUTION
# Mendukung dikotomus dan politomus
# ============================================================

raw_score_probability <- function(
    theta,
    items
) {

  distribution <- 1

  for (j in seq_len(nrow(items))) {

    p <- item_probability(

      theta,

      items[j, , drop = FALSE]
    )

    old <- distribution

    distribution <- numeric(

      length(old) +

        length(p) - 1
    )

    for (k in seq_along(p)) {

      idx <- seq_along(old) + k - 1

      distribution[idx] <-

        distribution[idx] +

        old * p[k]
    }
  }

  distribution
}

# ============================================================
# 11. SCORE TRANSFORMATION
# ============================================================

transform_score <- function(
    z,
    scale = "CEEB",
    custom_mean = 100,
    custom_sd = 15
) {

  switch(

    scale,

    "IQ" = 100 + 15 * z,

    "CEEB" = 500 + 100 * z,

    "T-score" = 50 + 10 * z,

    "Z-score" = z,

    "Standard" = 100 + 10 * z,

    "Scaled" = 10 + 3 * z,

    "Stanine" = pmin(
      9,
      pmax(
        1,
        floor(5.5 + 2 * z)
      )
    ),

    "Sten" = pmin(
      10,
      pmax(
        1,
        floor(6 + 2 * z)
      )
    ),

    "Percentile" = 100 * pnorm(z),

    "Custom" = custom_mean +
      custom_sd * z,

    stop("Skala tidak tersedia.")
  )
}

# ============================================================
# 12. RAW SCORE CONVERSION
# ============================================================

score_conversion <- function(
    items,
    method = "EAP",
    population_mean = 0,
    population_sd = 1,
    n_population = 10000,
    grid_points = 241
) {

  if (nrow(items) == 0) {
    return(data.frame())
  }

  if (
    !is.finite(population_mean) ||
    !is.finite(population_sd) ||
    population_sd <= 0 ||
    !is.finite(n_population) ||
    n_population < 1
  ) {
    stop("Parameter populasi tidak valid.")
  }

  max_score <- sum(
    items$max_score
  )

  raw <- 0:max_score

  # ----------------------------------------------------------
  # Integrasi numerik
  # ----------------------------------------------------------

  grid <- seq(

    population_mean -
      8 * population_sd,

    population_mean +
      8 * population_sd,

    length.out = grid_points
  )

  weights <- dnorm(

    grid,

    population_mean,

    population_sd
  )

  weights[c(1, length(weights))] <-

    weights[c(1, length(weights))] / 2

  weights <- weights / sum(weights)

  likelihood <- vapply(

    grid,

    function(th) {

      raw_score_probability(

        theta = th,

        items = items
      )
    },

    numeric(max_score + 1)
  )

  likelihood <- matrix(

    likelihood,

    nrow = max_score + 1,

    ncol = length(grid)
  )

  joint <- sweep(

    likelihood,

    2,

    weights,

    "*"
  )

  denominator <- rowSums(joint)

  marginal <- denominator /
    sum(denominator)

  # ----------------------------------------------------------
  # EAP
  # ----------------------------------------------------------

  theta_eap <- as.numeric(

    joint %*% grid

  ) / denominator

  second_moment <- as.numeric(

    joint %*% grid^2

  ) / denominator

  posterior_var <- pmax(

    0,

    second_moment - theta_eap^2
  )

  theta_eap[denominator <= 0] <- NA_real_

  posterior_var[denominator <= 0] <- NA_real_

  posterior_sd <- sqrt(
    posterior_var
  )

  # ----------------------------------------------------------
  # Inverse TCC
  # Menggunakan interpolasi kurva TCC
  # ----------------------------------------------------------

  lower <- min(
    -6,
    population_mean - 6 * population_sd
  )

  upper <- max(
    6,
    population_mean + 6 * population_sd
  )

  tcc_grid <- seq(
    lower,
    upper,
    length.out = 1001
  )

  tcc_values <- vapply(

    tcc_grid,

    function(th) {

      expected_test_score(

        th,

        items
      )
    },

    numeric(1)
  )

  theta_tcc <- approx(

    x = tcc_values,

    y = tcc_grid,

    xout = raw,

    rule = 2,

    ties = mean
  )$y

  boundary <- ifelse(

    raw <= min(tcc_values) |
      raw >= max(tcc_values),

    "Boundary",

    "Interior"
  )

  theta <- if (method == "EAP") {

    theta_eap

  } else {

    theta_tcc
  }

  # ----------------------------------------------------------
  # Standardisasi dan distribusi
  # ----------------------------------------------------------

  z <- (

    theta - population_mean

  ) / population_sd

  percent <- 100 * marginal

  cumulative <- cumsum(percent)

  percentile_raw <- cumulative -
    percent / 2

  percentile_theta <- 100 * pnorm(z)

  info <- vapply(

    theta,

    function(th) {

      if (!is.finite(th)) {
        return(NA_real_)
      }

      calculate_tif(
        items,
        theta = th
      )$TIF[1]
    },

    numeric(1)
  )

  sem <- ifelse(

    info > 0,

    1 / sqrt(info),

    NA_real_
  )

  result <- data.frame(

    Raw_Score = raw,

    Percent_Max_Score =
      100 * raw / max_score,

    Theta = theta,

    Theta_EAP = theta_eap,

    Theta_Inverse_TCC = theta_tcc,

    TCC_Status = boundary,

    Z_Score = z,

    Percentile = percentile_theta,

    Percentile_Raw = percentile_raw,

    Percent_Respondents = percent,

    Cumulative_Percent = cumulative,

    Expected_N = marginal *
      n_population,

    TIF = info,

    SEM = sem,

    Posterior_SD_EAP = posterior_sd
  )

  valid <- marginal > 0 &
    is.finite(posterior_var)

  attr(
    result,
    "reliability"
  ) <- if (any(valid)) {

    1 - sum(

      marginal[valid] *

        posterior_var[valid]

    ) / population_sd^2

  } else {

    NA_real_
  }

  result
}

# ============================================================
# 13. TABEL KONVERSI SKALA
# ============================================================

selected_scale_table <- function(
    d,
    scale = "CEEB",
    custom_mean = 100,
    custom_sd = 15
) {

  out <- d[, c(

    "Raw_Score",

    "Percent_Max_Score",

    "Theta",

    "Percentile",

    "Percentile_Raw",

    "Percent_Respondents",

    "Cumulative_Percent",

    "Expected_N",

    "TIF",

    "SEM",

    "Posterior_SD_EAP"

  )]

  out$Scaled_Score <- transform_score(

    d$Z_Score,

    scale,

    custom_mean,

    custom_sd
  )

  names(out)[
    names(out) == "Scaled_Score"
  ] <- paste0(
    "Score_",
    scale
  )

  out
}

all_scale_table <- function(
    d,
    custom_mean = 100,
    custom_sd = 15
) {

  z <- d$Z_Score

  data.frame(

    Raw_Score = d$Raw_Score,

    Theta = d$Theta,

    Z_Score = z,

    IQ = transform_score(z, "IQ"),

    CEEB = transform_score(z, "CEEB"),

    T_Score = transform_score(z, "T-score"),

    Standard = transform_score(z, "Standard"),

    Scaled = transform_score(z, "Scaled"),

    Stanine = transform_score(z, "Stanine"),

    Sten = transform_score(z, "Sten"),

    Percentile = transform_score(
      z,
      "Percentile"
    ),

    Custom = transform_score(
      z,
      "Custom",
      custom_mean,
      custom_sd
    ),

    Percent_Respondents =
      d$Percent_Respondents,

    Cumulative_Percent =
      d$Cumulative_Percent
  )
}

# ============================================================
# 14. DATA TABLE
# DEFAULT 100 ROW
# ============================================================

make_dt <- function(
    d,
    selection = "none",
    digits = 3
) {

  out <- DT::datatable(

    d,

    rownames = FALSE,

    filter = "top",

    selection = selection,

    options = list(

      pageLength = 100,

      scrollX = TRUE,

      scrollY = "480px",

      scrollCollapse = TRUE,

      autoWidth = TRUE,

      lengthMenu = list(

        c(10, 25, 50, 100, 200, 500, -1),

        c(
          "10", "25", "50", "100",
          "200", "500", "Semua"
        )
      )
    )
  )

  cols <- names(d)[
    vapply(d, is.numeric, logical(1))
  ]

  if (length(cols) > 0) {

    out <- DT::formatRound(
      out,
      cols,
      digits
    )
  }

  integer_cols <- intersect(

    c(
      "Raw_Score",
      "N_Items",
      "Item_No",
      "max_score",
      "Max_Score",
      "Stanine",
      "Sten",
      "Score_Stanine",
      "Score_Sten",
      "group"
    ),

    names(d)
  )

  if (length(integer_cols) > 0) {

    out <- DT::formatRound(

      out,

      integer_cols,

      0
    )
  }

  out
}

# ============================================================
# 15. THEME
# ============================================================

theme_ata <- function() {

  theme_minimal(
    base_size = 13
  ) +

    theme(

      plot.title = element_text(
        face = "bold",
        size = 16
      ),

      plot.subtitle = element_text(
        color = "gray40"
      ),

      legend.position = "bottom",

      legend.title = element_blank(),

      panel.grid.minor = element_blank(),

      axis.title = element_text(
        face = "bold"
      )
    )
}

# ============================================================
# 16. PLOT TIF + SEM
# DUA SUMBU Y
# TIF = MERAH
# SEM = BIRU
# ============================================================

plot_tif_sem <- function(d) {

  validate(

    need(

      nrow(d) > 0 &&
        any(d$TIF > 0, na.rm = TRUE),

      "Belum terdapat butir terpilih."
    )
  )

  max_tif <- max(
    d$TIF,
    na.rm = TRUE
  )

  valid_sem <- d$SEM[
    is.finite(d$SEM)
  ]

  max_sem <- if (
    length(valid_sem) > 0
  ) {
    max(valid_sem)
  } else {
    1
  }

  ratio <- max_tif / max_sem

  if (
    !is.finite(ratio) ||
    ratio <= 0
  ) {
    ratio <- 1
  }

  forms <- unique(d$Form)

  styles <- rep(

    form_dash,

    length.out = length(forms)
  )

  names(styles) <- forms

  ggplot(

    d,

    aes(

      x = Theta,

      group = Form,

      linetype = Form
    )
  ) +

    geom_line(

      aes(
        y = TIF,
        color = "TIF"
      ),

      linewidth = 1.15
    ) +

    geom_line(

      aes(
        y = SEM * ratio,
        color = "SEM"
      ),

      linewidth = 1.15,

      na.rm = TRUE
    ) +

    scale_color_manual(

      values = c(

        TIF = "#C62828",

        SEM = "#1565C0"
      )
    ) +

    scale_linetype_manual(

      values = styles
    ) +

    scale_y_continuous(

      name = "Test Information Function",

      sec.axis = sec_axis(

        ~ . / ratio,

        name = "Standard Error"
      )
    ) +

    geom_vline(

      xintercept = 0,

      color = "gray50",

      linetype = "dotted"
    ) +

    expand_limits(y = 0) +

    labs(

      title = "Test Information dan Standard Error",

      subtitle = paste(
        "Merah: informasi tes;",
        "biru: standard error;",
        "tipe garis: form"
      ),

      x = expression(theta)
    ) +

    theme_ata() +

    theme(

      axis.title.y.left =
        element_text(
          color = "#C62828"
        ),

      axis.text.y.left =
        element_text(
          color = "#C62828"
        ),

      axis.title.y.right =
        element_text(
          color = "#1565C0"
        ),

      axis.text.y.right =
        element_text(
          color = "#1565C0"
        )
    )
}

# ============================================================
# 17. PLOT TCC
# ============================================================

plot_tcc <- function(d) {

  ggplot(

    d,

    aes(
      Theta,
      Expected_Score,
      color = Form
    )
  ) +

    geom_line(
      linewidth = 1.2
    ) +

    labs(

      title = "Test Characteristic Curve",

      x = expression(theta),

      y = "Expected Raw Score"
    ) +

    theme_ata()
}

# ============================================================
# 18. ITEM CATEGORY TRACE PLOT
# ============================================================

plot_item_trace <- function(
    item,
    theta
) {

  p <- vapply(

    theta,

    function(th) {
      item_probability(th, item)
    },

    numeric(item$max_score[1] + 1)
  )

  d <- data.frame(

    Theta = rep(
      theta,
      each = nrow(p)
    ),

    Category = factor(

      rep(
        seq_len(nrow(p)) - 1,
        times = length(theta)
      )
    ),

    Probability = as.vector(p)
  )

  ggplot(

    d,

    aes(
      Theta,
      Probability,
      color = Category
    )
  ) +

    geom_line(
      linewidth = 1.2
    ) +

    scale_y_continuous(

      limits = c(0, 1)
    ) +

    labs(

      title = paste(

        "Category Response Curve -",

        item$id[1]
      ),

      subtitle = paste(
        "Model:",
        item$model[1]
      ),

      x = expression(theta),

      y = "Probability"
    ) +

    theme_ata()
}

# ============================================================
# 19. FUNGSI LAPORAN
# ============================================================

round_data <- function(
    d,
    digits = 3
) {

  d <- as.data.frame(d)

  for (v in names(d)) {

    if (is.numeric(d[[v]])) {

      d[[v]] <- round(
        d[[v]],
        digits
      )
    }
  }

  d
}

markdown_report <- function(
    tables,
    model,
    source
) {

  out <- c(

    "# Test Assembly Report",

    "",

    paste(
      "**Model IRT:**",
      model
    ),

    "",

    paste(
      "**Sumber rakitan:**",
      source
    ),

    "",

    paste(
      "**Tanggal laporan:**",
      Sys.Date()
    ),

    "",

    paste(
      "Laporan parameter butir,",
      "hasil perakitan, informasi tes,",
      "standard error dan konversi skor."
    ),

    ""
  )

  for (nm in names(tables)) {

    d <- round_data(
      tables[[nm]]
    )

    if (nrow(d) == 0) {
      next
    }

    table_md <- knitr::kable(

      d,

      format = "pipe",

      row.names = FALSE
    )

    out <- c(

      out,

      paste("##", nm),

      "",

      as.character(table_md),

      ""
    )
  }

  out <- c(

    out,

    "## Catatan Metodologis",

    "",

    paste(
      "1. Parameter butir diasumsikan",
      "berada pada metrik yang sama."
    ),

    paste(
      "2. Distribusi kemampuan",
      "populasi diasumsikan normal."
    ),

    paste(
      "3. Persentase responden",
      "merupakan estimasi teoretis."
    ),

    paste(
      "4. EAP skor mentah berbeda",
      "dari EAP pola respons individual."
    ),

    paste(
      "5. Skala IQ hanya merupakan",
      "metrik penskalaan."
    ),

    paste(
      "6. Informasi tes menggunakan",
      "asumsi independensi lokal."
    )
  )

  paste(
    out,
    collapse = "\n"
  )
}

# ============================================================
# 20. UI
# ============================================================

ui <- dashboardPage(

  skin = "blue",

  dashboardHeader(

    title = "IRT Test Assembly",

    titleWidth = 300
  ),

  dashboardSidebar(

    width = 300,

    sidebarMenu(

      id = "main_menu",

      menuItem(

        "Automatic Assembly",

        tabName = "automatic",

        icon = icon("cogs")
      ),

      menuItem(

        "Manual Assembly",

        tabName = "manual",

        icon = icon("list")
      ),

      menuItem(

        "Score Conversion",

        tabName = "conversion",

        icon = icon("calculator")
      ),

      menuItem(

        "Laporan",

        tabName = "report",

        icon = icon("file")
      )
    ),

    hr(),

    div(

      style = "padding:12px;",

      h4("BANK SOAL"),

      radioButtons(

        "item_type",

        "Jenis Butir",

        choices = c(

          "Dikotomus" = "dichotomous",

          "Politomus" = "polytomous"
        ),

        selected = "dichotomous"
      ),

      uiOutput("model_ui"),

      radioButtons(

        "source",

        "Sumber Data",

        choices = c(

          "Data Simulasi" = "simulation",

          "Upload CSV/XLSX" = "upload",

          "Input Manual" = "manual_input"
        ),

        selected = "simulation"
      ),

      conditionalPanel(

        condition =
          "input.source == 'simulation'",

        numericInput(

          "nitems",

          "Jumlah Butir",

          value = 300,

          min = 5,

          max = 5000
        ),

        conditionalPanel(

          condition =
            "input.item_type == 'polytomous'",

          numericInput(

            "ncat",

            "Jumlah Kategori",

            value = 5,

            min = 2,

            max = 10
          )
        ),

        numericInput(

          "ncontent",

          "Jumlah Konten",

          value = 3,

          min = 1,

          max = 10
        ),

        numericInput(

          "seed",

          "Random Seed",

          value = 123
        )
      ),

      conditionalPanel(

        condition =
          "input.source == 'upload'",

        fileInput(

          "file",

          "Upload Bank Soal",

          accept = c(".csv", ".xlsx")
        )
      ),

      conditionalPanel(

        condition =
          "input.source == 'manual_input'",

        actionButton(

          "example_input",

          "Contoh Format Data",

          width = "100%"
        ),

        br(),
        br(),

        textAreaInput(

          "manual_input_text",

          "Paste Parameter dari Excel",

          value = "",

          rows = 10,

          placeholder =
            "id\ta\tb\tc\tcontent"
        ),

        helpText(
          "Gunakan tabel tab-separated atau CSV."
        )
      ),

      actionButton(

        "load_pool",

        "Proses Bank Soal",

        icon = icon("database"),

        class = "btn-primary",

        width = "100%"
      ),

      hr(),

      h4("PENGATURAN PLOT"),

      sliderInput(

        "theta_range",

        "Rentang Theta",

        min = -6,

        max = 6,

        value = c(-4, 4),

        step = 0.5
      )
    )
  ),

  dashboardBody(

    tags$head(

      tags$style(HTML("

        .content-wrapper {
          background-color:#f4f6f9;
        }

        .box {
          border-radius:6px;
        }

        .small-box {
          border-radius:6px;
        }

        .small-box h3 {
          font-size:27px;
        }

        .sidebar .form-group {
          color:#eeeeee;
        }

        .sidebar h4 {
          color:white;
        }

        .dataTables_wrapper {
          font-size:12px;
        }

        .report-container {
          background:white;
          padding:30px;
          max-width:1150px;
          margin:auto;
          line-height:1.6;
          overflow-x:auto;
        }

        .report-container h1 {
          color:#243447;
          font-size:32px;
          border-bottom:2px solid #ddd;
          padding-bottom:15px;
        }

        .report-container h2 {
          font-size:22px;
          color:#34495e;
          margin-top:30px;
        }

        .report-container table {
          border-collapse:collapse;
          width:100%;
          font-size:12px;
          margin-bottom:25px;
        }

        .report-container th {
          background:#edf2f7;
          padding:8px;
          border-bottom:2px solid #aaa;
        }

        .report-container td {
          padding:6px;
          border-bottom:1px solid #ddd;
        }

        .report-container tr:nth-child(even) {
          background:#fafafa;
        }

      "))
    ),

    tabItems(

      # ======================================================
      # MENU 1: AUTOMATIC ASSEMBLY
      # ======================================================

      tabItem(

        tabName = "automatic",

        h2("Automated Test Assembly"),

        fluidRow(

          valueBoxOutput(
            "vb_pool",
            width = 3
          ),

          valueBoxOutput(
            "vb_model",
            width = 3
          ),

          valueBoxOutput(
            "vb_forms",
            width = 3
          ),

          valueBoxOutput(
            "vb_length",
            width = 3
          )
        ),

        fluidRow(

          box(

            title = "Spesifikasi Assembly",

            width = 3,

            status = "primary",

            solidHeader = TRUE,

            numericInput(

              "num_form",

              "Jumlah Form",

              value = 4,

              min = 1,

              max = 30
            ),

            numericInput(

              "len",

              "Butir per Form",

              value = 30,

              min = 1
            ),

            numericInput(

              "max_use",

              "Maksimum Penggunaan Butir",

              value = 1,

              min = 1
            ),

            selectInput(

              "objective",

              "Fungsi Objektif",

              choices = c(

                "Maximize TIF" = "tif_max",

                "Maximize B" = "b_max",

                "Minimize B" = "b_min",

                "Target Mean B" = "b_target",

                "Target Mean dan SD B" =
                  "b_mean_sd"
              ),

              selected = "tif_max"
            ),

            conditionalPanel(

              condition =
                "input.objective == 'tif_max'",

              sliderInput(

                "target_theta",

                "Rentang Theta Target",

                min = -4,

                max = 4,

                value = c(-1, 1),

                step = 0.5
              ),

              numericInput(

                "theta_step",

                "Interval Theta",

                value = 0.5,

                min = 0.1
              )
            ),

            conditionalPanel(

              condition = "
                input.objective == 'b_target' ||
                input.objective == 'b_mean_sd'
              ",

              numericInput(

                "target_mean",

                "Target Mean B",

                value = 0,

                step = 0.1
              )
            ),

            conditionalPanel(

              condition =
                "input.objective == 'b_mean_sd'",

              numericInput(

                "target_sd",

                "Target SD B",

                value = 1,

                min = 0.1
              )
            ),

            hr(),

            checkboxInput(

              "use_content",

              "Kendala Konten",

              FALSE
            ),

            conditionalPanel(

              condition =
                "input.use_content == true",

              uiOutput(
                "content_constraints"
              )
            ),

            checkboxInput(

              "use_group",

              "Group-Based Assembly",

              FALSE
            ),

            checkboxInput(

              "use_time",

              "Kendala Durasi",

              FALSE
            ),

            conditionalPanel(

              condition =
                "input.use_time == true",

              numericInput(
                "min_time",
                "Durasi Minimum (Menit)",
                25,
                min = 0
              ),

              numericInput(
                "max_time",
                "Durasi Maksimum (Menit)",
                35,
                min = 1
              )
            ),

            checkboxInput(

              "use_max_score",

              "Kendala Skor Maksimum",

              FALSE
            ),

            conditionalPanel(

              condition =
                "input.use_max_score == true",

              numericInput(

                "target_max_score",

                "Skor Maksimum per Form",

                value = 120,

                min = 1
              )
            ),

            hr(),

            selectInput(

              "solver",

              "Solver",

              choices = c(

                "lp_solve" = "lpsolve",

                "GLPK" = "glpk"
              )
            ),

            numericInput(

              "time_limit",

              "Time Limit (Detik)",

              value = 60,

              min = 1
            ),

            actionButton(

              "run_ata",

              "Jalankan Assembly",

              class = "btn-success",

              icon = icon("play"),

              width = "100%"
            ),

            br(),
            br(),

            verbatimTextOutput(
              "assembly_status"
            )
          ),

          box(

            title = "Hasil Analisis",

            width = 9,

            status = "primary",

            solidHeader = TRUE,

            tabsetPanel(

              tabPanel(

                "1. Bank Soal",

                br(),

                DTOutput("table_pool")
              ),

              tabPanel(

                "2. Assembly",

                br(),

                uiOutput(
                  "result_form_ui"
                ),

                DTOutput(
                  "table_assembly"
                )
              ),

              tabPanel(

                "3. Statistik Form",

                br(),

                DTOutput(
                  "table_statistics"
                )
              ),

              tabPanel(

                "4. TIF & SEM",

                br(),

                plotOutput(

                  "ata_tif_sem_plot",

                  height = "550px"
                )
              ),

              tabPanel(

                "5. Tabel TIF & SEM",

                br(),

                DTOutput(
                  "ata_tif_sem_table"
                )
              ),

              tabPanel(

                "6. TCC",

                br(),

                plotOutput(

                  "ata_tcc_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "7. Konten",

                br(),

                DTOutput(
                  "ata_content_table"
                )
              ),

              tabPanel(

                "8. Overlap",

                br(),

                DTOutput(
                  "ata_overlap_table"
                )
              ),

              tabPanel(

                "9. Kesulitan",

                br(),

                plotOutput(

                  "ata_difficulty_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "10. Item Trace",

                br(),

                uiOutput(
                  "trace_item_ui"
                ),

                plotOutput(

                  "item_trace_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "11. Item Information",

                br(),

                plotOutput(

                  "item_info_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "12. Parameter Step",

                br(),

                DTOutput(
                  "step_parameter_table"
                )
              )
            )
          )
        )
      ),

      # ======================================================
      # MENU 2: MANUAL ASSEMBLY
      # ======================================================

      tabItem(

        tabName = "manual",

        h2("Manual Test Assembly"),

        fluidRow(

          valueBoxOutput(
            "vb_manual_n",
            width = 3
          ),

          valueBoxOutput(
            "vb_manual_b",
            width = 3
          ),

          valueBoxOutput(
            "vb_manual_score",
            width = 3
          ),

          valueBoxOutput(
            "vb_manual_tif",
            width = 3
          )
        ),

        fluidRow(

          box(

            title = "Pemilihan Butir",

            width = 5,

            status = "primary",

            solidHeader = TRUE,

            numericInput(

              "manual_target",

              "Target Jumlah Butir",

              value = 30,

              min = 1
            ),

            fluidRow(

              column(

                6,

                actionButton(

                  "select_all_manual",

                  "Pilih Semua",

                  class = "btn-primary",

                  width = "100%"
                )
              ),

              column(

                6,

                actionButton(

                  "clear_manual",

                  "Reset",

                  class = "btn-danger",

                  width = "100%"
                )
              )
            ),

            br(),

            helpText(

              paste(

                "Klik baris untuk memilih",

                "atau membatalkan pilihan butir.",

                "Grafik langsung diperbarui."
              )
            ),

            DTOutput(
              "manual_pool"
            )
          ),

          box(

            title = "Hasil Rakitan Manual",

            width = 7,

            status = "success",

            solidHeader = TRUE,

            uiOutput(
              "manual_progress"
            ),

            tabsetPanel(

              tabPanel(

                "1. TIF & SEM",

                br(),

                checkboxInput(

                  "compare_ata",

                  "Bandingkan dengan ATA",

                  FALSE
                ),

                plotOutput(

                  "manual_tif_sem_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "2. Butir Terpilih",

                br(),

                DTOutput(
                  "manual_selected"
                )
              ),

              tabPanel(

                "3. Statistik Form",

                br(),

                DTOutput(
                  "manual_statistics"
                )
              ),

              tabPanel(

                "4. Tabel TIF & SEM",

                br(),

                DTOutput(
                  "manual_tif_sem_table"
                )
              ),

              tabPanel(

                "5. TCC",

                br(),

                plotOutput(

                  "manual_tcc_plot",

                  height = "480px"
                )
              ),

              tabPanel(

                "6. Konten",

                br(),

                DTOutput(
                  "manual_content_table"
                )
              ),

              tabPanel(

                "7. Kesulitan",

                br(),

                plotOutput(

                  "manual_difficulty_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "8. Konversi Skor",

                br(),

                selectInput(

                  "manual_scale",

                  "Skala Skor",

                  choices = scale_choices,

                  selected = "CEEB"
                ),

                conditionalPanel(

                  condition =
                    "input.manual_scale == 'Custom'",

                  numericInput(

                    "manual_custom_mean",

                    "Mean Skala",

                    100
                  ),

                  numericInput(

                    "manual_custom_sd",

                    "SD Skala",

                    15,

                    min = 0.1
                  )
                ),

                DTOutput(
                  "manual_conversion_table"
                )
              ),

              tabPanel(

                "9. Distribusi Skor",

                br(),

                plotOutput(

                  "manual_distribution_plot",

                  height = "500px"
                )
              )
            )
          )
        )
      ),

      # ======================================================
      # MENU 3: SCORE CONVERSION
      # ======================================================

      tabItem(

        tabName = "conversion",

        h2("Score Conversion and Scaling"),

        fluidRow(

          valueBoxOutput(
            "vb_conv_max",
            width = 3
          ),

          valueBoxOutput(
            "vb_conv_mean",
            width = 3
          ),

          valueBoxOutput(
            "vb_conv_sd",
            width = 3
          ),

          valueBoxOutput(
            "vb_conv_reliability",
            width = 3
          )
        ),

        fluidRow(

          box(

            title = "Pengaturan Konversi",

            width = 3,

            status = "primary",

            solidHeader = TRUE,

            selectInput(

              "conversion_source",

              "Sumber Rakitan",

              choices = c(

                "Automatic Assembly" = "ata",

                "Manual Assembly" = "manual"
              )
            ),

            conditionalPanel(

              condition =
                "input.conversion_source == 'ata'",

              uiOutput(
                "conversion_form_ui"
              )
            ),

            selectInput(

              "theta_method",

              "Estimasi Theta",

              choices = c(

                "EAP Skor Mentah" = "EAP",

                "Inverse TCC" = "TCC"
              ),

              selected = "EAP"
            ),

            numericInput(

              "population_mean",

              "Mean Populasi Theta",

              value = 0,

              step = 0.1
            ),

            numericInput(

              "population_sd",

              "SD Populasi Theta",

              value = 1,

              min = 0.1,

              step = 0.1
            ),

            numericInput(

              "population_n",

              "Jumlah Responden Teoretis",

              value = 10000,

              min = 1
            ),

            numericInput(

              "grid_points",

              "Jumlah Titik Integrasi",

              value = 241,

              min = 81,

              max = 1001,

              step = 40
            ),

            hr(),

            selectInput(

              "score_scale",

              "Skala Skor",

              choices = scale_choices,

              selected = "CEEB"
            ),

            conditionalPanel(

              condition =
                "input.score_scale == 'Custom'",

              numericInput(

                "custom_mean",

                "Mean Skala",

                100
              ),

              numericInput(

                "custom_sd",

                "SD Skala",

                15,

                min = 0.1
              )
            ),

            helpText(

              paste(

                "Persentase responden",

                "merupakan hasil estimasi",

                "distribusi teoretis IRT."
              )
            )
          ),

          box(

            title = "Hasil Konversi",

            width = 9,

            status = "success",

            solidHeader = TRUE,

            tabsetPanel(

              tabPanel(

                "1. Konversi Skor",

                br(),

                DTOutput(
                  "conversion_table"
                )
              ),

              tabPanel(

                "2. Semua Skala",

                br(),

                DTOutput(
                  "all_scales_table"
                )
              ),

              tabPanel(

                "3. Statistik",

                br(),

                DTOutput(
                  "conversion_statistics_table"
                )
              ),

              tabPanel(

                "4. Distribusi Skor",

                br(),

                plotOutput(

                  "raw_distribution_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "5. Raw - Theta",

                br(),

                plotOutput(

                  "raw_theta_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "6. Skala",

                br(),

                plotOutput(

                  "scaled_score_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "7. Distribusi Skala",

                br(),

                plotOutput(

                  "scaled_distribution_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "8. Persentil",

                br(),

                plotOutput(

                  "percentile_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "9. TIF & SEM",

                br(),

                plotOutput(

                  "conversion_info_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "10. Antar Form",

                br(),

                plotOutput(

                  "comparison_plot",

                  height = "500px"
                )
              ),

              tabPanel(

                "11. Detail Estimasi",

                br(),

                DTOutput(
                  "conversion_detail_table"
                )
              )
            )
          )
        )
      ),

      # ======================================================
      # MENU 4: REPORTING
      # ======================================================

      tabItem(

        tabName = "report",

        h2("Laporan Analisis"),

        fluidRow(

          box(

            title = "Pengaturan Laporan",

            width = 3,

            status = "primary",

            solidHeader = TRUE,

            selectInput(

              "report_source",

              "Sumber Laporan",

              choices = c(

                "Automatic Assembly" = "ata",

                "Manual Assembly" = "manual",

                "Keduanya" = "both"
              ),

              selected = "both"
            ),

            checkboxGroupInput(

              "report_sections",

              "Bagian Laporan",

              choices = c(

                "Bank Soal" = "pool",

                "Parameter Step" = "step",

                "Hasil Assembly" = "assembly",

                "Statistik Form" = "statistics",

                "Komposisi Konten" = "content",

                "Overlap" = "overlap",

                "TIF dan SEM" = "information",

                "Konversi Skor" = "conversion",

                "Semua Skala" = "scales"
              ),

              selected = c(

                "pool",

                "step",

                "assembly",

                "statistics",

                "content",

                "overlap",

                "information",

                "conversion",

                "scales"
              )
            ),

            numericInput(

              "report_digits",

              "Jumlah Desimal",

              3,

              min = 0,

              max = 6
            ),

            actionButton(

              "generate_report",

              "Generate Laporan",

              class = "btn-success",

              width = "100%"
            ),

            hr(),

            downloadButton(

              "download_md",

              "Unduh Markdown",

              class = "btn-default"
            ),

            br(),
            br(),

            downloadButton(

              "download_rmd",

              "Unduh RMarkdown",

              class = "btn-default"
            ),

            br(),
            br(),

            downloadButton(

              "download_html",

              "Unduh HTML (RPubs)",

              class = "btn-primary"
            ),

            br(),
            br(),

            downloadButton(

              "download_word",

              "Unduh Word (Officer)",

              class = "btn-primary"
            )
          ),

          box(

            title = "Preview Laporan",

            width = 9,

            status = "success",

            solidHeader = TRUE,

            tabsetPanel(

              tabPanel(

                "1. HTML Report",

                br(),

                uiOutput(
                  "report_preview"
                )
              ),

              tabPanel(

                "2. Markdown Source",

                br(),

                verbatimTextOutput(
                  "markdown_source"
                )
              ),

              tabPanel(

                "3. Word Report",

                br(),

                h3("Laporan Microsoft Word"),

                p(

                  paste(

                    "Seluruh tabel ditulis menggunakan",

                    "officer::body_add_table().",

                    "Tidak menggunakan flextable."
                  )
                ),

                tableOutput(
                  "report_summary"
                )
              )
            )
          )
        )
      )
    )
  )
)

# ============================================================
# 21. SERVER
# ============================================================

server <- function(
    input,
    output,
    session
) {

  # ==========================================================
  # A. REACTIVE VALUES
  # ==========================================================

  pool_rv <- reactiveVal(

    validate_pool(

      simulate_pool(
        model = "Rasch"
      ),

      model = "Rasch"
    )
  )

  assembly_rv <- reactiveVal(NULL)

  report_rv <- reactiveVal(NULL)

  status_rv <- reactiveVal(
    "Assembly belum dijalankan."
  )

  theta_grid <- reactive({

    seq(

      input$theta_range[1],

      input$theta_range[2],

      by = 0.05
    )
  })

  # ==========================================================
  # B. MODEL DEFAULT
  # ==========================================================

  output$model_ui <- renderUI({

    if (
      input$item_type == "dichotomous"
    ) {

      selectInput(

        "model",

        "Model IRT",

        choices = c(

          "Rasch",

          "2PL",

          "3PL"
        ),

        selected = "Rasch"
      )

    } else {

      selectInput(

        "model",

        "Model IRT",

        choices = c(

          "PCM",

          "GPCM",

          "GRM"
        ),

        selected = "PCM"
      )
    }
  })

  # ==========================================================
  # C. CONTOH INPUT MANUAL
  # ==========================================================

  observeEvent(input$example_input, {

    req(input$model)

    if (
      input$item_type == "dichotomous"
    ) {

      d <- data.frame(

        id = paste0(
          "I",
          1:5
        ),

        a = 1,

        b = c(
          -2, -1, 0, 1, 2
        ),

        c = 0,

        content = c(
          "A", "A", "B", "B", "C"
        ),

        time = 60
      )

    } else {

      d <- data.frame(

        id = paste0(
          "P",
          1:5
        ),

        a = 1,

        b1 = c(
          -2, -1.5, -1, -0.5, 0
        ),

        b2 = c(
          -1, -0.5, 0, 0.5, 1
        ),

        b3 = c(
          0, 0.5, 1, 1.5, 2
        ),

        b4 = c(
          1, 1.5, 2, 2.5, 3
        ),

        content = c(
          "A", "A", "B", "B", "C"
        ),

        time = 60
      )
    }

    txt <- paste(

      capture.output(

        write.table(

          d,

          sep = "\t",

          row.names = FALSE,

          quote = FALSE
        )
      ),

      collapse = "\n"
    )

    updateTextAreaInput(

      session,

      "manual_input_text",

      value = txt
    )
  })

  # ==========================================================
  # D. LOAD BANK SOAL
  # ==========================================================

  observeEvent(input$load_pool, {

    tryCatch({

      req(input$model)

      if (
        input$source == "simulation"
      ) {

        d <- simulate_pool(

          nitems = input$nitems,

          model = input$model,

          ncat = if (
            is.null(input$ncat)
          ) {
            5
          } else {
            input$ncat
          },

          ncontent = input$ncontent,

          seed = input$seed
        )

      } else if (
        input$source == "upload"
      ) {

        if (is.null(input$file)) {
          stop("Upload file terlebih dahulu.")
        }

        ext <- tolower(

          tools::file_ext(

            input$file$name
          )
        )

        d <- switch(

          ext,

          csv = read.csv(

            input$file$datapath,

            check.names = FALSE
          ),

          xlsx = readxl::read_excel(

            input$file$datapath
          ),

          stop("Format file tidak didukung.")
        )

      } else {

        txt <- input$manual_input_text

        if (!nzchar(trimws(txt))) {
          stop("Data manual masih kosong.")
        }

        sep <- if (
          grepl("\t", txt)
        ) {
          "\t"
        } else if (
          grepl(";", txt)
        ) {
          ";"
        } else {
          ","
        }

        d <- read.table(

          text = txt,

          header = TRUE,

          sep = sep,

          check.names = FALSE,

          fill = TRUE,

          na.strings = c("", "NA"),

          comment.char = "",

          stringsAsFactors = FALSE
        )
      }

      d <- validate_pool(

        d,

        input$model
      )

      pool_rv(d)

      assembly_rv(NULL)

      report_rv(NULL)

      DT::selectRows(

        DT::dataTableProxy("manual_pool"),

        NULL
      )

      status_rv(

        paste(

          nrow(d),

          "butir",

          input$model,

          "berhasil diproses."
        )
      )

      showNotification(

        "Bank soal berhasil diproses.",

        type = "message"
      )

    }, error = function(e) {

      showNotification(

        conditionMessage(e),

        type = "error",

        duration = 15
      )
    })
  })

  # ==========================================================
  # E. VALUE BOX
  # ==========================================================

  output$vb_pool <- renderValueBox({

    valueBox(

      nrow(pool_rv()),

      "Butir dalam Bank",

      icon = icon("database"),

      color = "blue"
    )
  })

  output$vb_model <- renderValueBox({

    valueBox(

      pool_rv()$model[1],

      "Model IRT Aktif",

      icon = icon("cogs"),

      color = "purple"
    )
  })

  output$vb_forms <- renderValueBox({

    val <- if (
      is.null(assembly_rv())
    ) {
      input$num_form
    } else {
      length(assembly_rv()$items)
    }

    valueBox(

      val,

      "Jumlah Form",

      icon = icon("copy"),

      color = "aqua"
    )
  })

  output$vb_length <- renderValueBox({

    val <- if (
      is.null(assembly_rv())
    ) {
      input$len
    } else {
      nrow(
        assembly_rv()$items[[1]]
      )
    }

    valueBox(

      val,

      "Butir per Form",

      icon = icon("list"),

      color = "green"
    )
  })

  output$table_pool <- renderDT({

    make_dt(pool_rv())

  }, server = TRUE)

  # ==========================================================
  # F. PARAMETER STEP
  # ==========================================================

  step_data <- reactive({

    d <- pool_rv()

    cols <- grep(

      "^b[0-9]+$",

      names(d),

      value = TRUE
    )

    if (length(cols) == 0) {
      return(data.frame())
    }

    d[, c(

      "id",

      "model",

      "a",

      "b",

      cols,

      "max_score"

    ), drop = FALSE]
  })

  output$step_parameter_table <- renderDT({

    d <- step_data()

    validate(

      need(

        nrow(d) > 0,

        "Parameter step hanya untuk model politomus."
      )
    )

    make_dt(d)
  })

  # ==========================================================
  # G. CONTENT CONSTRAINT
  # ==========================================================

  output$content_constraints <- renderUI({

    lev <- sort(
      unique(pool_rv()$content)
    )

    req(input$len)

    quota <- rep(

      floor(input$len / length(lev)),

      length(lev)
    )

    remainder <- input$len %% length(lev)

    if (remainder > 0) {

      quota[seq_len(remainder)] <-

        quota[seq_len(remainder)] + 1
    }

    tagList(

      lapply(

        seq_along(lev),

        function(i) {

          numericInput(

            paste0("quota_", i),

            paste("Konten", lev[i]),

            value = quota[i],

            min = 0
          )
        }
      )
    )
  })

  # ==========================================================
  # H. AUTOMATIC TEST ASSEMBLY
  # ==========================================================

  observeEvent(input$run_ata, {

    pool <- pool_rv()

    assembly_rv(NULL)

    report_rv(NULL)

    status_rv(
      "Menjalankan optimasi..."
    )

    tryCatch({

      nform <- input$num_form

      len <- input$len

      max_use <- input$max_use

      spec <- c(
        nform,
        len,
        max_use
      )

      if (
        any(!is.finite(spec)) ||
        any(spec < 1) ||
        any(spec != floor(spec))
      ) {
        stop("Spesifikasi assembly tidak valid.")
      }

      if (
        len > nrow(pool) ||
        nform * len >
          nrow(pool) * min(max_use, nform)
      ) {
        stop("Jumlah bank soal tidak mencukupi.")
      }

      withProgress(

        message = "Automated Test Assembly",

        value = 0,

        {

          # --------------------------------------------------
          # ATA menggunakan pool pembantu.
          # Untuk politomus, a,b,c di pool ini hanya
          # memenuhi struktur xxIRT.
          # Informasi politomus dihitung secara eksternal.
          # --------------------------------------------------

          solver_pool <- data.frame(

            id = seq_len(nrow(pool)),

            a = pool$a,

            b = pool$b,

            c = pool$c,

            content = pool$content,

            time = ifelse(

              is.finite(pool$time),

              pool$time,

              0
            ),

            group = pool$group,

            max_score = pool$max_score
          )

          incProgress(
            0.1,
            detail = "Inisialisasi"
          )

          if (isTRUE(input$use_group)) {

            x <- xxIRT::ata(

              solver_pool,

              num_form = nform,

              len = len,

              max_use = max_use,

              group = "group"
            )

          } else {

            x <- xxIRT::ata(

              solver_pool,

              num_form = nform,

              len = len,

              max_use = max_use
            )
          }

          # --------------------------------------------------
          # OBJECTIVE
          # --------------------------------------------------

          incProgress(

            0.2,

            detail = "Fungsi objektif"
          )

          if (input$objective == "b_max") {

            x <- xxIRT::ata_obj_relative(

              x,

              coef = pool$b - min(pool$b),

              mode = "max"
            )
          }

          if (input$objective == "b_min") {

            x <- xxIRT::ata_obj_relative(

              x,

              coef = pool$b - min(pool$b),

              mode = "min"
            )
          }

          if (
            input$objective %in%
              c("b_target", "b_mean_sd")
          ) {

            x <- xxIRT::ata_obj_absolute(

              x,

              coef = pool$b,

              target = input$target_mean * len
            )
          }

          if (
            input$objective == "b_mean_sd"
          ) {

            x <- xxIRT::ata_obj_absolute(

              x,

              coef = (

                pool$b - input$target_mean

              )^2,

              target = input$target_sd^2 * len
            )
          }

          if (
            input$objective == "tif_max"
          ) {

            if (
              !is.finite(input$theta_step) ||
              input$theta_step <= 0
            ) {
              stop("Interval theta harus positif.")
            }

            th_grid <- seq(

              input$target_theta[1],

              input$target_theta[2],

              by = input$theta_step
            )

            for (th in th_grid) {

              coef_info <- vapply(

                seq_len(nrow(pool)),

                function(j) {

                  item_information(

                    th,

                    pool[j, , drop = FALSE]
                  )
                },

                numeric(1)
              )

              x <- xxIRT::ata_obj_relative(

                x,

                coef = coef_info,

                mode = "max"
              )
            }
          }

          # --------------------------------------------------
          # CONSTRAINT
          # --------------------------------------------------

          incProgress(

            0.2,

            detail = "Kendala perakitan"
          )

          if (isTRUE(input$use_content)) {

            lev <- sort(
              unique(pool$content)
            )

            quota <- vapply(

              seq_along(lev),

              function(i) {

                z <- input[[
                  paste0("quota_", i)
                ]]

                if (is.null(z)) {
                  stop("Kuota belum tersedia.")
                }

                as.numeric(z)
              },

              numeric(1)
            )

            if (
              any(!is.finite(quota)) ||
              any(quota < 0) ||
              any(quota != floor(quota)) ||
              sum(quota) != len
            ) {

              stop(

                "Total kuota konten harus sama dengan panjang tes."
              )
            }

            for (i in seq_along(lev)) {

              x <- xxIRT::ata_constraint(

                x,

                coef = as.numeric(

                  pool$content == lev[i]
                ),

                min = quota[i],

                max = quota[i]
              )
            }
          }

          if (isTRUE(input$use_time)) {

            if (
              any(!is.finite(pool$time))
            ) {
              stop("Data durasi belum lengkap.")
            }

            if (
              input$min_time >
                input$max_time
            ) {
              stop("Rentang durasi tidak valid.")
            }

            x <- xxIRT::ata_constraint(

              x,

              coef = pool$time,

              min = input$min_time * 60,

              max = input$max_time * 60
            )
          }

          if (isTRUE(input$use_max_score)) {

            x <- xxIRT::ata_constraint(

              x,

              coef = pool$max_score,

              min = input$target_max_score,

              max = input$target_max_score
            )
          }

          # --------------------------------------------------
          # SOLVER
          # --------------------------------------------------

          incProgress(

            0.2,

            detail = "Optimasi"
          )

          start <- Sys.time()

          solve_args <- list(

            x = x,

            as.list = TRUE
          )

          fml <- names(

            formals(
              xxIRT::ata_solve
            )
          )

          if ("solver" %in% fml) {

            solve_args$solver <-
              input$solver
          }

          if ("time_limit" %in% fml) {

            solve_args$time_limit <-
              input$time_limit

          } else if ("timeout" %in% fml) {

            solve_args$timeout <-
              input$time_limit
          }

          x <- do.call(

            xxIRT::ata_solve,

            solve_args
          )

          if (
            is.null(x$items) ||
            length(x$items) == 0
          ) {

            stop(
              "Solver tidak menemukan solusi."
            )
          }

          # --------------------------------------------------
          # PEMETAAN KE PARAMETER ASLI
          # --------------------------------------------------

          forms <- lapply(

            x$items,

            function(d) {

              idx <- as.integer(

                as.character(d$id)
              )

              if (

                anyNA(idx) ||

                any(idx < 1) ||

                any(idx > nrow(pool)) ||

                anyDuplicated(idx)

              ) {
                stop("Indeks hasil assembly tidak valid.")
              }

              pool[idx, , drop = FALSE]
            }
          )

          names(forms) <- paste(

            "Form",

            seq_along(forms)
          )

          # --------------------------------------------------
          # VALIDASI SOLUSI
          # --------------------------------------------------

          if (
            length(forms) != nform
          ) {
            stop("Jumlah form tidak sesuai.")
          }

          if (

            any(

              vapply(

                forms,

                nrow,

                integer(1)

              ) != len
            )
          ) {
            stop("Panjang form tidak sesuai.")
          }

          ids <- unlist(

            lapply(

              forms,

              function(z) z$id
            )
          )

          if (
            any(table(ids) > max_use)
          ) {
            stop("Batas penggunaan butir dilanggar.")
          }

          for (z in forms) {

            if (isTRUE(input$use_content)) {

              counts <- table(

                factor(

                  z$content,

                  levels = lev
                )
              )

              if (
                any(as.numeric(counts) != quota)
              ) {
                stop("Kuota konten tidak terpenuhi.")
              }
            }

            if (isTRUE(input$use_group)) {

              for (g in unique(z$group)) {

                if (
                  sum(z$group == g) !=
                    sum(pool$group == g)
                ) {
                  stop("Kendala group tidak terpenuhi.")
                }
              }
            }

            if (isTRUE(input$use_time)) {

              t <- sum(z$time) / 60

              if (
                t < input$min_time - 1e-6 ||
                t > input$max_time + 1e-6
              ) {
                stop("Kendala durasi tidak terpenuhi.")
              }
            }

            if (
              isTRUE(input$use_max_score) &&
              sum(z$max_score) !=
                input$target_max_score
            ) {

              stop(
                "Kendala skor maksimum tidak terpenuhi."
              )
            }
          }

          elapsed <- as.numeric(

            difftime(

              Sys.time(),

              start,

              units = "secs"
            )
          )

          assembly_rv(

            list(

              items = forms,

              solver = x,

              objective = input$objective,

              elapsed = elapsed
            )
          )

          status_rv(

            paste0(

              "Solusi layak diperoleh.\n",

              "Model: ", pool$model[1], "\n",

              "Jumlah Form: ", nform, "\n",

              "Butir per Form: ", len, "\n",

              "Butir unik: ",

              length(unique(ids)), "\n",

              "Waktu: ",

              round(elapsed, 2),

              " detik"
            )
          )

          incProgress(

            0.3,

            detail = "Selesai"
          )
        }
      )

    }, error = function(e) {

      status_rv(

        paste(

          "Assembly gagal:",

          conditionMessage(e)
        )
      )

      showNotification(

        conditionMessage(e),

        type = "error",

        duration = 15
      )
    })
  })

  output$assembly_status <- renderText({

    status_rv()
  })

  # ==========================================================
  # I. ATA REACTIVE DATA
  # ==========================================================

  ata_forms <- reactive({

    validate(

      need(

        !is.null(assembly_rv()),

        "Jalankan assembly terlebih dahulu."
      )
    )

    assembly_rv()$items
  })

  combine_forms <- function(forms) {

    bind_rows(

      lapply(

        seq_along(forms),

        function(i) {

          d <- forms[[i]]

          d$Form <- names(forms)[i]

          d$Item_No <- seq_len(nrow(d))

          d
        }
      )
    ) %>%

      select(

        Form,

        Item_No,

        everything()
      )
  }

  ata_data <- reactive({

    combine_forms(
      ata_forms()
    )
  })

  ata_statistics <- reactive({

    forms <- ata_forms()

    bind_rows(

      lapply(

        seq_along(forms),

        function(i) {

          summarize_form(

            forms[[i]],

            names(forms)[i]
          )
        }
      )
    )
  })

  ata_info <- reactive({

    forms <- ata_forms()

    bind_rows(

      lapply(

        seq_along(forms),

        function(i) {

          calculate_tif(

            forms[[i]],

            theta_grid(),

            names(forms)[i]
          )
        }
      )
    )
  })

  # ==========================================================
  # J. ATA OUTPUT
  # ==========================================================

  output$result_form_ui <- renderUI({

    forms <- ata_forms()

    selectInput(

      "result_form",

      "Pilih Form",

      choices = c(

        "Semua",

        names(forms)
      )
    )
  })

  output$table_assembly <- renderDT({

    d <- ata_data()

    req(input$result_form)

    if (input$result_form != "Semua") {

      d <- d[

        d$Form == input$result_form,

        ,

        drop = FALSE
      ]
    }

    make_dt(d)
  })

  output$table_statistics <- renderDT({

    make_dt(
      ata_statistics()
    )
  })

  output$ata_tif_sem_plot <- renderPlot({

    plot_tif_sem(
      ata_info()
    )

  }, res = 110)

  output$ata_tif_sem_table <- renderDT({

    d <- ata_info() %>%

      pivot_wider(

        names_from = Form,

        values_from = c(TIF, SEM)
      )

    make_dt(d)
  })

  output$ata_tcc_plot <- renderPlot({

    forms <- ata_forms()

    d <- bind_rows(

      lapply(

        seq_along(forms),

        function(i) {

          calculate_tcc(

            forms[[i]],

            theta_grid(),

            names(forms)[i]
          )
        }
      )
    )

    plot_tcc(d)

  }, res = 110)

  # ==========================================================
  # K. COMPOSITION AND OVERLAP
  # ==========================================================

  ata_content <- reactive({

    ata_data() %>%

      count(

        Form,

        content,

        name = "N"
      ) %>%

      complete(

        Form,

        content = sort(

          unique(pool_rv()$content)
        ),

        fill = list(N = 0)
      )
  })

  output$ata_content_table <- renderDT({

    d <- ata_content() %>%

      pivot_wider(

        names_from = content,

        values_from = N,

        values_fill = 0
      )

    make_dt(d)
  })

  overlap_data <- function(forms) {

    n <- length(forms)

    mat <- matrix(

      0,

      n,

      n
    )

    rownames(mat) <- names(forms)

    colnames(mat) <- names(forms)

    for (i in seq_len(n)) {

      for (j in seq_len(n)) {

        mat[i, j] <- length(

          intersect(

            forms[[i]]$id,

            forms[[j]]$id
          )
        )
      }
    }

    data.frame(

      Form = rownames(mat),

      mat,

      check.names = FALSE
    )
  }

  output$ata_overlap_table <- renderDT({

    make_dt(

      overlap_data(
        ata_forms()
      ),

      digits = 0
    )
  })

  output$ata_difficulty_plot <- renderPlot({

    ggplot(

      ata_data(),

      aes(

        Form,

        b,

        fill = Form
      )
    ) +

      geom_boxplot(

        alpha = 0.5,

        outlier.shape = NA
      ) +

      geom_jitter(

        width = 0.12,

        size = 2,

        alpha = 0.6
      ) +

      geom_hline(

        yintercept = 0,

        linetype = "dashed"
      ) +

      labs(

        title = "Distribusi Kesulitan Antar Form",

        x = NULL,

        y = "Parameter B / Mean Step"
      ) +

      theme_ata()

  }, res = 110)

  # ==========================================================
  # L. ITEM TRACE
  # ==========================================================

  output$trace_item_ui <- renderUI({

    selectizeInput(

      "trace_item",

      "Pilih Butir",

      choices = pool_rv()$id,

      selected = pool_rv()$id[1]
    )
  })

  trace_item_data <- reactive({

    req(input$trace_item)

    d <- pool_rv()

    z <- d[

      d$id == input$trace_item,

      ,

      drop = FALSE
    ]

    req(nrow(z) == 1)

    z
  })

  output$item_trace_plot <- renderPlot({

    plot_item_trace(

      trace_item_data(),

      theta_grid()
    )

  }, res = 110)

  output$item_info_plot <- renderPlot({

    item <- trace_item_data()

    d <- calculate_tif(

      item,

      theta_grid(),

      item$id[1]
    )

    ggplot(

      d,

      aes(Theta, TIF)
    ) +

      geom_line(

        color = "#C62828",

        linewidth = 1.2
      ) +

      labs(

        title = paste(

          "Item Information -",

          item$id[1]
        ),

        x = expression(theta),

        y = "Item Information"
      ) +

      theme_ata()

  }, res = 110)

  # ==========================================================
  # MENU 2: LIVE MANUAL ASSEMBLY
  # ==========================================================

  # Tabel bank soal tidak berubah ketika
  # pengguna memilih butir.
  #
  # Pemilihan baris langsung menjadi
  # sumber reactive rakitan manual.
  # ==========================================================

  output$manual_pool <- renderDT({

    make_dt(

      pool_rv(),

      selection = list(

        mode = "multiple",

        target = "row"
      )
    )

  }, server = TRUE)

  manual_data <- reactive({

    pool <- pool_rv()

    selected <- input$manual_pool_rows_selected

    if (length(selected) == 0) {

      return(
        pool[0, , drop = FALSE]
      )
    }

    selected <- sort(

      unique(

        selected[

          selected >= 1 &

            selected <= nrow(pool)
        ]
      )
    )

    pool[

      selected,

      ,

      drop = FALSE
    ]
  })

  # ----------------------------------------------------------
  # SELECT ALL / RESET
  # ----------------------------------------------------------

  observeEvent(input$select_all_manual, {

    DT::selectRows(

      DT::dataTableProxy("manual_pool"),

      seq_len(nrow(pool_rv()))
    )
  })

  observeEvent(input$clear_manual, {

    DT::selectRows(

      DT::dataTableProxy("manual_pool"),

      NULL
    )
  })

  # ==========================================================
  # M. LIVE VALUE BOX
  # ==========================================================

  output$vb_manual_n <- renderValueBox({

    valueBox(

      nrow(manual_data()),

      "Butir Terpilih",

      icon = icon("check"),

      color = "blue"
    )
  })

  output$vb_manual_b <- renderValueBox({

    d <- manual_data()

    val <- if (nrow(d) > 0) {

      sprintf(
        "%.3f",
        mean(d$b)
      )

    } else {

      "-"
    }

    valueBox(

      val,

      "Mean Difficulty",

      icon = icon("chart-line"),

      color = "aqua"
    )
  })

  output$vb_manual_score <- renderValueBox({

    valueBox(

      sum(manual_data()$max_score),

      "Skor Maksimum",

      icon = icon("list"),

      color = "green"
    )
  })

  output$vb_manual_tif <- renderValueBox({

    val <- calculate_tif(

      manual_data(),

      theta = 0
    )$TIF[1]

    valueBox(

      sprintf("%.3f", val),

      "Informasi Theta = 0",

      icon = icon("signal"),

      color = "purple"
    )
  })

  # ==========================================================
  # N. LIVE PROGRESS
  # ==========================================================

  output$manual_progress <- renderUI({

    req(input$manual_target)

    n <- nrow(manual_data())

    target <- max(

      1,

      input$manual_target
    )

    percent <- 100 * n / target

    color <- if (n == target) {

      "progress-bar-success"

    } else if (n > target) {

      "progress-bar-warning"

    } else {

      "progress-bar-info"
    }

    tagList(

      h4(

        paste(

          n,

          "/",

          target,

          "Butir"
        )
      ),

      div(

        class = "progress",

        div(

          class = paste(

            "progress-bar",

            color
          ),

          style = paste0(

            "width:",

            min(percent, 100),

            "%;"
          ),

          paste0(

            round(percent, 1),

            "%"
          )
        )
      )
    )
  })

  # ==========================================================
  # O. MANUAL STATISTICS
  # ==========================================================

  output$manual_selected <- renderDT({

    make_dt(
      manual_data()
    )
  })

  output$manual_statistics <- renderDT({

    make_dt(

      summarize_form(

        manual_data(),

        "Manual Form"
      )
    )
  })

  # ==========================================================
  # P. LIVE TIF + SEM
  # ==========================================================

  manual_info <- reactive({

    calculate_tif(

      items = manual_data(),

      theta = theta_grid(),

      form_name = "Manual Form"
    )
  })

  output$manual_tif_sem_plot <- renderPlot({

    validate(

      need(

        nrow(manual_data()) > 0,

        "Klik butir pada tabel sebelah kiri."
      )
    )

    d <- manual_info()

    if (

      isTRUE(input$compare_ata) &&

      !is.null(assembly_rv())

    ) {

      d <- bind_rows(

        d,

        ata_info()
      )
    }

    plot_tif_sem(d)

  }, res = 110)

  output$manual_tif_sem_table <- renderDT({

    make_dt(

      manual_info()
    )
  })

  output$manual_tcc_plot <- renderPlot({

    validate(

      need(

        nrow(manual_data()) > 0,

        "Pilih butir terlebih dahulu."
      )
    )

    d <- calculate_tcc(

      manual_data(),

      theta_grid(),

      "Manual Form"
    )

    plot_tcc(d)

  }, res = 110)

  # ==========================================================
  # Q. MANUAL CONTENT & DIFFICULTY
  # ==========================================================

  output$manual_content_table <- renderDT({

    d <- manual_data() %>%

      count(

        content,

        name = "N"
      ) %>%

      complete(

        content = sort(

          unique(pool_rv()$content)
        ),

        fill = list(N = 0)
      ) %>%

      mutate(

        Percent = if (
          sum(N) > 0
        ) {

          100 * N / sum(N)

        } else {

          0
        }
      )

    make_dt(d)
  })

  output$manual_difficulty_plot <- renderPlot({

    d <- manual_data()

    validate(

      need(

        nrow(d) > 0,

        "Pilih butir terlebih dahulu."
      )
    )

    d <- d %>%

      arrange(b) %>%

      mutate(

        Item = factor(

          id,

          levels = id
        )
      )

    ggplot(

      d,

      aes(

        Item,

        b,

        color = content
      )
    ) +

      geom_point(size = 3) +

      geom_hline(

        yintercept = mean(d$b),

        color = "red",

        linetype = "dashed"
      ) +

      coord_flip() +

      labs(

        title = "Kesulitan Butir Terpilih",

        x = NULL,

        y = "B / Mean Step"
      ) +

      theme_ata()

  }, res = 110)

  # ==========================================================
  # R. KONVERSI MANUAL
  # Debounce untuk mengurangi komputasi ketika
  # banyak butir diklik secara berturut-turut.
  # TIF tidak menggunakan debounce ini.
  # ==========================================================

  manual_score_items <- debounce(

    manual_data,

    millis = 500
  )

  manual_conversion <- reactive({

    d <- manual_score_items()

    validate(

      need(

        nrow(d) > 0,

        "Pilih butir terlebih dahulu."
      )
    )

    score_conversion(

      d,

      method = "EAP",

      population_mean = 0,

      population_sd = 1,

      n_population = 10000
    )
  })

  output$manual_conversion_table <- renderDT({

    d <- manual_conversion()

    req(input$manual_scale)

    cm <- if (
      is.null(input$manual_custom_mean)
    ) {
      100
    } else {
      input$manual_custom_mean
    }

    cs <- if (
      is.null(input$manual_custom_sd)
    ) {
      15
    } else {
      input$manual_custom_sd
    }

    make_dt(

      selected_scale_table(

        d,

        input$manual_scale,

        cm,

        cs
      )
    )
  })

  output$manual_distribution_plot <- renderPlot({

    d <- manual_conversion()

    ggplot(

      d,

      aes(

        Raw_Score,

        Percent_Respondents
      )
    ) +

      geom_col(

        fill = "#2980B9",

        width = 0.9
      ) +

      labs(

        title = "Distribusi Skor Mentah",

        x = "Skor Mentah",

        y = "Persentase Responden"
      ) +

      theme_ata()

  }, res = 110)

  # ==========================================================
  # MENU 3: SCORE CONVERSION
  # ==========================================================

  output$conversion_form_ui <- renderUI({

    forms <- ata_forms()

    selectInput(

      "conversion_form",

      "Pilih Form",

      choices = names(forms)
    )
  })

  conversion_items <- reactive({

    if (

      input$conversion_source == "ata"

    ) {

      forms <- ata_forms()

      req(input$conversion_form)

      d <- forms[[
        input$conversion_form
      ]]

    } else {

      d <- manual_data()
    }

    validate(

      need(

        !is.null(d) && nrow(d) > 0,

        "Belum terdapat hasil rakitan."
      )
    )

    d
  })

  conversion_data <- reactive({

    d <- conversion_items()

    score_conversion(

      items = d,

      method = input$theta_method,

      population_mean = input$population_mean,

      population_sd = input$population_sd,

      n_population = input$population_n,

      grid_points = input$grid_points
    )
  })

  custom_mean <- reactive({

    if (is.null(input$custom_mean)) {

      100

    } else {

      input$custom_mean
    }
  })

  custom_sd <- reactive({

    if (is.null(input$custom_sd)) {

      15

    } else {

      input$custom_sd
    }
  })

  scaled_data <- reactive({

    d <- conversion_data()

    d$Scaled_Score <- transform_score(

      d$Z_Score,

      input$score_scale,

      custom_mean(),

      custom_sd()
    )

    d
  })

  # ==========================================================
  # S. CONVERSION STATISTICS
  # ==========================================================

  conversion_statistics <- reactive({

    d <- scaled_data()

    p <- d$Percent_Respondents / 100

    weighted_stats <- function(x) {

      valid <- is.finite(x) &
        is.finite(p) &
        p > 0

      if (!any(valid)) {
        return(c(NA_real_, NA_real_))
      }

      w <- p[valid] /
        sum(p[valid])

      x <- x[valid]

      mu <- sum(w * x)

      sigma <- sqrt(

        sum(

          w * (x - mu)^2
        )
      )

      c(mu, sigma)
    }

    raw_stat <- weighted_stats(
      d$Raw_Score
    )

    theta_stat <- weighted_stats(
      d$Theta
    )

    scale_stat <- weighted_stats(
      d$Scaled_Score
    )

    data.frame(

      N_Items = nrow(
        conversion_items()
      ),

      Max_Score = max(
        d$Raw_Score
      ),

      Mean_Raw = raw_stat[1],

      SD_Raw = raw_stat[2],

      Mean_Theta = theta_stat[1],

      SD_Theta = theta_stat[2],

      Mean_Scaled = scale_stat[1],

      SD_Scaled = scale_stat[2],

      Reliability_EAP = attr(

        conversion_data(),

        "reliability"
      ),

      Total_Percent = sum(

        d$Percent_Respondents
      )
    )
  })

  output$vb_conv_max <- renderValueBox({

    valueBox(

      conversion_statistics()$Max_Score[1],

      "Skor Maksimum",

      icon = icon("list"),

      color = "blue"
    )
  })

  output$vb_conv_mean <- renderValueBox({

    valueBox(

      sprintf(

        "%.2f",

        conversion_statistics()$Mean_Raw[1]
      ),

      "Mean Skor Mentah",

      icon = icon("chart-line"),

      color = "aqua"
    )
  })

  output$vb_conv_sd <- renderValueBox({

    valueBox(

      sprintf(

        "%.2f",

        conversion_statistics()$SD_Raw[1]
      ),

      "SD Skor Mentah",

      icon = icon("chart-bar"),

      color = "green"
    )
  })

  output$vb_conv_reliability <- renderValueBox({

    valueBox(

      sprintf(

        "%.3f",

        conversion_statistics()$Reliability_EAP[1]
      ),

      "Reliabilitas Marginal EAP",

      icon = icon("check"),

      color = "purple"
    )
  })

  output$conversion_statistics_table <- renderDT({

    make_dt(

      conversion_statistics()
    )
  })

  # ==========================================================
  # T. CONVERSION TABLE
  # ==========================================================

  output$conversion_table <- renderDT({

    make_dt(

      selected_scale_table(

        conversion_data(),

        input$score_scale,

        custom_mean(),

        custom_sd()
      )
    )
  })

  output$all_scales_table <- renderDT({

    make_dt(

      all_scale_table(

        conversion_data(),

        custom_mean(),

        custom_sd()
      )
    )
  })

  output$conversion_detail_table <- renderDT({

    make_dt(

      conversion_data()
    )
  })

  # ==========================================================
  # U. SCORE PLOTS
  # ==========================================================

  output$raw_distribution_plot <- renderPlot({

    d <- conversion_data()

    ggplot(

      d,

      aes(

        Raw_Score,

        Percent_Respondents
      )
    ) +

      geom_col(

        fill = "#2980B9",

        width = 0.85
      ) +

      geom_vline(

        xintercept =

          conversion_statistics()$Mean_Raw,

        color = "red",

        linetype = "dashed"
      ) +

      labs(

        title = "Distribusi Skor Mentah Teoretis",

        x = "Skor Mentah",

        y = "Persentase Responden (%)"
      ) +

      theme_ata()

  }, res = 110)

  output$raw_theta_plot <- renderPlot({

    d <- conversion_data() %>%

      select(

        Raw_Score,

        Theta_EAP,

        Theta_Inverse_TCC
      ) %>%

      pivot_longer(

        -Raw_Score,

        names_to = "Method",

        values_to = "Theta"
      )

    ggplot(

      d,

      aes(

        Raw_Score,

        Theta,

        color = Method
      )
    ) +

      geom_line(linewidth = 1.2) +

      geom_point(size = 1.5) +

      labs(

        title = "Skor Mentah ke Theta",

        x = "Skor Mentah",

        y = expression(theta)
      ) +

      theme_ata()

  }, res = 110)

  output$scaled_score_plot <- renderPlot({

    d <- scaled_data()

    p <- ggplot(

      d,

      aes(

        Raw_Score,

        Scaled_Score
      )
    )

    if (

      input$score_scale %in%
        c("Stanine", "Sten")

    ) {

      p <- p +

        geom_step(

          color = "#2980B9",

          linewidth = 1.2
        )

    } else {

      p <- p +

        geom_line(

          color = "#2980B9",

          linewidth = 1.2
        )
    }

    p +

      geom_point(size = 1.5) +

      labs(

        title = paste(

          "Konversi Skor",

          input$score_scale
        ),

        x = "Skor Mentah",

        y = input$score_scale
      ) +

      theme_ata()

  }, res = 110)

  output$scaled_distribution_plot <- renderPlot({

    d <- scaled_data() %>%

      mutate(

        Score = round(

          Scaled_Score,

          if (
            input$score_scale %in%
              c("Stanine", "Sten")
          ) {
            0
          } else {
            2
          }
        )
      ) %>%

      group_by(Score) %>%

      summarise(

        Percent = sum(
          Percent_Respondents
        ),

        .groups = "drop"
      )

    ggplot(

      d,

      aes(

        factor(Score),

        Percent
      )
    ) +

      geom_col(

        fill = "#2980B9"
      ) +

      labs(

        title = paste(

          "Distribusi Skor",

          input$score_scale
        ),

        x = input$score_scale,

        y = "Persentase Responden"
      ) +

      theme_ata() +

      theme(

        axis.text.x = element_text(

          angle = 90,

          hjust = 1
        )
      )

  }, res = 110)

  output$percentile_plot <- renderPlot({

    d <- conversion_data() %>%

      select(

        Raw_Score,

        Percentile,

        Percentile_Raw,

        Cumulative_Percent
      ) %>%

      pivot_longer(

        -Raw_Score,

        names_to = "Method",

        values_to = "Percent"
      )

    ggplot(

      d,

      aes(

        Raw_Score,

        Percent,

        color = Method
      )
    ) +

      geom_line(linewidth = 1.2) +

      geom_hline(

        yintercept = c(25, 50, 75),

        color = "gray50",

        linetype = "dashed"
      ) +

      coord_cartesian(

        ylim = c(0, 100)
      ) +

      labs(

        title = "Persentil dan Distribusi Kumulatif",

        x = "Skor Mentah",

        y = "Persentase"
      ) +

      theme_ata()

  }, res = 110)

  output$conversion_info_plot <- renderPlot({

    d <- calculate_tif(

      conversion_items(),

      theta_grid(),

      "Selected Form"
    )

    plot_tif_sem(d)

  }, res = 110)

  # ==========================================================
  # V. COMPARISON BETWEEN FORMS
  # ==========================================================

  available_forms <- function(source) {

    forms <- list()

    if (
      source %in% c("ata", "both") &&
      !is.null(assembly_rv())
    ) {

      forms <- assembly_rv()$items
    }

    if (
      source %in% c("manual", "both") &&
      nrow(manual_data()) > 0
    ) {

      forms[["Manual Form"]] <-

        manual_data()
    }

    forms
  }

  comparison_data <- reactive({

    forms <- available_forms("both")

    validate(

      need(

        length(forms) > 0,

        "Belum terdapat form."
      )
    )

    bind_rows(

      lapply(

        seq_along(forms),

        function(i) {

          d <- score_conversion(

            forms[[i]],

            method = input$theta_method,

            population_mean = input$population_mean,

            population_sd = input$population_sd,

            n_population = input$population_n,

            grid_points = input$grid_points
          )

          d$Form <- names(forms)[i]

          d
        }
      )
    )
  })

  output$comparison_plot <- renderPlot({

    d <- comparison_data()

    d$Scaled_Score <- transform_score(

      d$Z_Score,

      input$score_scale,

      custom_mean(),

      custom_sd()
    )

    p <- ggplot(

      d,

      aes(

        Percent_Max_Score,

        Scaled_Score,

        color = Form
      )
    )

    if (
      input$score_scale %in%
        c("Stanine", "Sten")
    ) {

      p <- p +
        geom_step(linewidth = 1.2)

    } else {

      p <- p +
        geom_line(linewidth = 1.2)
    }

    p +

      labs(

        title = "Konversi Skor Antar Form",

        x = "Persentase Skor Maksimum",

        y = input$score_scale
      ) +

      theme_ata()

  }, res = 110)

  # ==========================================================
  # MENU 4: REPORT GENERATION
  # ==========================================================

  observeEvent(input$generate_report, {

    tryCatch({

      pool <- pool_rv()

      forms <- available_forms(

        input$report_source
      )

      sections <- input$report_sections

      tables <- list()

      withProgress(

        message = "Menyusun laporan",

        value = 0,

        {

          # --------------------------------------------------
          # BANK SOAL
          # --------------------------------------------------

          if ("pool" %in% sections) {

            tables[["Bank Soal"]] <-

              pool
          }

          if (
            "step" %in% sections &&
            nrow(step_data()) > 0
          ) {

            tables[["Parameter Step"]] <-

              step_data()
          }

          incProgress(0.15)

          # --------------------------------------------------
          # HASIL ASSEMBLY
          # --------------------------------------------------

          if (length(forms) > 0) {

            assembled <- combine_forms(forms)

            if ("assembly" %in% sections) {

              tables[["Hasil Assembly"]] <-

                assembled
            }

            if ("statistics" %in% sections) {

              tables[["Statistik Form"]] <-

                bind_rows(

                  lapply(

                    seq_along(forms),

                    function(i) {

                      summarize_form(

                        forms[[i]],

                        names(forms)[i]
                      )
                    }
                  )
                )
            }

            if ("content" %in% sections) {

              tables[["Komposisi Konten"]] <-

                assembled %>%

                count(

                  Form,

                  content,

                  name = "N"
                )
            }

            if ("overlap" %in% sections) {

              tables[["Overlap Antar Form"]] <-

                overlap_data(forms)
            }

            incProgress(0.20)

            # ------------------------------------------------
            # INFORMASI DAN SEM
            # ------------------------------------------------

            if ("information" %in% sections) {

              info <- bind_rows(

                lapply(

                  seq_along(forms),

                  function(i) {

                    calculate_tif(

                      forms[[i]],

                      seq(

                        input$theta_range[1],

                        input$theta_range[2],

                        by = 0.25
                      ),

                      names(forms)[i]
                    )
                  }
                )
              )

              tables[["Test Information dan SEM"]] <-

                info
            }

            incProgress(0.15)

            # ------------------------------------------------
            # KONVERSI SKOR
            # ------------------------------------------------

            if (

              any(

                c("conversion", "scales") %in%
                  sections
              )
            ) {

              for (i in seq_along(forms)) {

                d <- score_conversion(

                  items = forms[[i]],

                  method = input$theta_method,

                  population_mean =
                    input$population_mean,

                  population_sd =
                    input$population_sd,

                  n_population =
                    input$population_n,

                  grid_points =
                    input$grid_points
                )

                if ("conversion" %in% sections) {

                  nm <- paste(

                    "Konversi Skor",

                    names(forms)[i]
                  )

                  tables[[nm]] <-

                    selected_scale_table(

                      d,

                      input$score_scale,

                      custom_mean(),

                      custom_sd()
                    )
                }

                if ("scales" %in% sections) {

                  nm <- paste(

                    "Semua Skala",

                    names(forms)[i]
                  )

                  tables[[nm]] <-

                    all_scale_table(

                      d,

                      custom_mean(),

                      custom_sd()
                    )
                }
              }
            }
          }

          if (length(tables) == 0) {

            stop(

              "Belum ada tabel yang dapat dilaporkan."
            )
          }

          tables <- lapply(

            tables,

            round_data,

            digits = input$report_digits
          )

          md <- markdown_report(

            tables,

            model = pool$model[1],

            source = input$report_source
          )

          md <- paste0(

            md,

            "\n\n## Pengaturan Konversi\n\n",

            "- Metode: ",

            input$theta_method,

            "\n- Mean theta: ",

            input$population_mean,

            "\n- SD theta: ",

            input$population_sd,

            "\n- Skala: ",

            input$score_scale,

            "\n- Jumlah responden teoretis: ",

            input$population_n,

            "\n"
          )

          report_rv(

            list(

              tables = tables,

              markdown = md,

              model = pool$model[1],

              source = input$report_source
            )
          )

          incProgress(0.50)
        }
      )

      if (length(forms) == 0) {

        showNotification(

          paste(

            "Belum ada hasil rakitan.",

            "Laporan hanya memuat bank soal",

            "dan parameter yang tersedia."
          ),

          type = "warning"
        )

      } else {

        showNotification(

          "Laporan berhasil disusun.",

          type = "message"
        )
      }

    }, error = function(e) {

      showNotification(

        conditionMessage(e),

        type = "error",

        duration = 15
      )
    })
  })

  # ==========================================================
  # W. PREVIEW HTML - RPUBS STYLE
  # ==========================================================

  output$report_preview <- renderUI({

    validate(

      need(

        !is.null(report_rv()),

        "Klik Generate Laporan terlebih dahulu."
      )
    )

    md <- report_rv()$markdown

    html <- markdown::markdownToHTML(

      text = md,

      fragment.only = TRUE
    )

    div(

      class = "report-container",

      HTML(html)
    )
  })

  output$markdown_source <- renderText({

    req(report_rv())

    report_rv()$markdown
  })

  output$report_summary <- renderTable({

    req(report_rv())

    tables <- report_rv()$tables

    data.frame(

      Tabel = names(tables),

      Baris = vapply(

        tables,

        nrow,

        integer(1)
      ),

      Kolom = vapply(

        tables,

        ncol,

        integer(1)
      )
    )
  })

  # ==========================================================
  # X. DOWNLOAD MARKDOWN
  # ==========================================================

  output$download_md <- downloadHandler(

    filename = function() {

      paste0(

        "Laporan_Test_Assembly_",

        Sys.Date(),

        ".md"
      )
    },

    content = function(file) {

      req(report_rv())

      writeLines(

        enc2utf8(

          report_rv()$markdown
        ),

        file,

        useBytes = TRUE
      )
    }
  )

  # ==========================================================
  # Y. DOWNLOAD R MARKDOWN
  # ==========================================================

  make_rmd <- function(md) {

    c(

      "---",

      'title: "Test Assembly Report"',

      'author: "IRT Test Assembly Dashboard"',

      paste0(

        'date: "',

        Sys.Date(),

        '"'
      ),

      "output:",

      "  html_document:",

      "    theme: readable",

      "    toc: true",

      "    toc_float: true",

      "    number_sections: true",

      "    self_contained: true",

      "---",

      "",

      md
    )
  }

  output$download_rmd <- downloadHandler(

    filename = function() {

      paste0(

        "Laporan_Test_Assembly_",

        Sys.Date(),

        ".Rmd"
      )
    },

    content = function(file) {

      req(report_rv())

      writeLines(

        enc2utf8(

          make_rmd(

            report_rv()$markdown
          )
        ),

        file,

        useBytes = TRUE
      )
    }
  )

  # ==========================================================
  # Z. DOWNLOAD HTML
  # ==========================================================

  output$download_html <- downloadHandler(

    filename = function() {

      paste0(

        "Laporan_Test_Assembly_",

        Sys.Date(),

        ".html"
      )
    },

    content = function(file) {

      req(report_rv())

      temp_dir <- tempfile(

        "report_"
      )

      dir.create(temp_dir)

      on.exit(

        unlink(

          temp_dir,

          recursive = TRUE
        ),

        add = TRUE
      )

      if (rmarkdown::pandoc_available()) {

        rmd_file <- file.path(

          temp_dir,

          "report.Rmd"
        )

        writeLines(

          enc2utf8(

            make_rmd(

              report_rv()$markdown
            )
          ),

          rmd_file,

          useBytes = TRUE
        )

        result <- rmarkdown::render(

          input = rmd_file,

          output_format = "html_document",

          output_file = "report.html",

          output_dir = temp_dir,

          quiet = TRUE,

          envir = new.env(

            parent = globalenv()
          )
        )

        ok <- file.copy(

          result,

          file,

          overwrite = TRUE
        )

        if (!ok) {
          stop("Gagal menyalin laporan HTML.")
        }

      } else {

        # Fallback jika Pandoc tidak tersedia

        html <- markdown::markdownToHTML(

          text = report_rv()$markdown,

          fragment.only = FALSE
        )

        writeLines(

          enc2utf8(html),

          file,

          useBytes = TRUE
        )
      }
    }
  )

  # ==========================================================
  # AA. DOWNLOAD WORD
  # OFFICER TANPA FLEXTABLE
  # ==========================================================

  output$download_word <- downloadHandler(

    filename = function() {

      paste0(

        "Laporan_Test_Assembly_",

        Sys.Date(),

        ".docx"
      )
    },

    content = function(file) {

      req(report_rv())

      report <- report_rv()

      doc <- officer::read_docx()

      # ------------------------------------------------------
      # Landscape untuk tabel yang lebar
      # ------------------------------------------------------

      section <- officer::prop_section(

        page_size = officer::page_size(

          orient = "landscape"
        ),

        page_margins = officer::page_mar(

          top = 0.6,

          bottom = 0.6,

          left = 0.6,

          right = 0.6
        )
      )

      doc <- officer::body_set_default_section(

        doc,

        section
      )

      # ------------------------------------------------------
      # Judul
      # ------------------------------------------------------

      doc <- officer::body_add_par(

        doc,

        "TEST ASSEMBLY REPORT",

        style = "heading 1"
      )

      doc <- officer::body_add_par(

        doc,

        paste(

          "Model IRT:",

          report$model
        )
      )

      doc <- officer::body_add_par(

        doc,

        paste(

          "Sumber rakitan:",

          report$source
        )
      )

      doc <- officer::body_add_par(

        doc,

        paste(

          "Tanggal:",

          Sys.Date()
        )
      )

      # ------------------------------------------------------
      # Semua tabel
      # ------------------------------------------------------

      for (nm in names(report$tables)) {

        d <- report$tables[[nm]]

        if (nrow(d) == 0) {
          next
        }

        doc <- officer::body_add_par(

          doc,

          nm,

          style = "heading 2"
        )

        # Tabel terlalu lebar dibagi beberapa panel.
        # Kolom pertama dipertahankan sebagai identitas.

        max_columns <- 9

        if (ncol(d) <= max_columns) {

          doc <- officer::body_add_table(

            doc,

            value = as.data.frame(d),

            header = TRUE
          )

        } else {

          remaining <- seq.int(

            2,

            ncol(d)
          )

          groups <- split(

            remaining,

            ceiling(

              seq_along(remaining) /
                (max_columns - 1)
            )
          )

          for (j in seq_along(groups)) {

            dd <- d[, c(

              1,

              groups[[j]]

            ), drop = FALSE]

            doc <- officer::body_add_par(

              doc,

              paste(

                "Panel",

                j,

                "dari",

                length(groups)
              )
            )

            doc <- officer::body_add_table(

              doc,

              value = as.data.frame(dd),

              header = TRUE
            )
          }
        }

        doc <- officer::body_add_par(

          doc,

          ""
        )
      }

      # ------------------------------------------------------
      # Catatan metodologis
      # ------------------------------------------------------

      doc <- officer::body_add_par(

        doc,

        "Catatan Metodologis",

        style = "heading 2"
      )

      notes <- c(

        paste(

          "Parameter butir diasumsikan",

          "berada pada metrik yang sama."
        ),

        paste(

          "Distribusi skor merupakan",

          "distribusi teoretis dari model IRT."
        ),

        paste(

          "Informasi politomus dihitung",

          "berdasarkan model PCM, GPCM, atau GRM."
        ),

        paste(

          "Reliabilitas marginal didasarkan",

          "pada posterior EAP skor mentah."
        ),

        paste(

          "Skala IQ hanya menunjukkan",

          "metrik penskalaan."
        )
      )

      for (note in notes) {

        doc <- officer::body_add_par(

          doc,

          note
        )
      }

      print(

        doc,

        target = file
      )
    }
  )
}

# ============================================================
# 22. RUN APPLICATION
# ============================================================

shinyApp(

  ui = ui,

  server = server
)
