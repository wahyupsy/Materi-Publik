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
# 1. PACKAGES
# ============================================================
packages <- c("shiny","shinydashboard","lavaan","semTools","MASS","DT","ggplot2","dplyr","tidyr","readxl","officer","DiagrammeR","htmltools")
options(repos=c(CRAN="https://cloud.r-project.org"),timeout=600)
missing <- setdiff(packages,rownames(installed.packages()))
if(length(missing)) install.packages(missing,dependencies=NA)
library(shiny)
library(shinydashboard)
library(lavaan)
library(semTools)
library(DT)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(officer)
library(DiagrammeR)
options(shiny.maxRequestSize=100*1024^2)
# ============================================================
# 2. FUNGSI UMUM
# ============================================================
# ============================================================
# DETEKSI OTOMATIS KATEGORI DATA EMPIRIS
# ============================================================
detect_categories <- function(d,items) {
  values <- unlist(lapply(d[,items,drop=FALSE],function(x) {
    v <- suppressWarnings(as.numeric(as.character(x)))
    if(any(!is.na(x)&!is.finite(v))) stop("Terdapat respons bukan numerik.")
    v
  }),use.names=FALSE)
  values <- sort(unique(values[is.finite(values)]))
  if(length(values)<2) stop("Minimal diperlukan dua kategori respons.")
  if(any(values!=floor(values))) stop("Kategori respons harus bilangan bulat.")
  start <- min(values)
  end <- max(values)
  if(!start%in%c(0,1)) stop("Kategori harus dimulai dari 0 atau 1.")
  ncat <- end-start+1
  missing <- setdiff(seq(start,end),values)
  list(start=start,end=end,ncat=ncat,type=if(ncat==2) "Dikotomus" else "Politomus",values=values,missing=missing)
}
make_dt <- function(d, digits=3) {
  d <- as.data.frame(d)
  if(!ncol(d)) d <- data.frame(Status="Belum ada hasil.")
  out <- DT::datatable(d, rownames=FALSE, filter="top", options=list(pageLength=100,scrollX=TRUE,lengthMenu=c(10,25,50,100,200)))
  cols <- names(d)[vapply(d,is.numeric,logical(1))]
  if(length(cols)) out <- DT::formatRound(out,cols,digits)
  out
}
theme_mi <- function() {
  theme_minimal(base_size=13)+theme(plot.title=element_text(face="bold",size=16),legend.position="bottom",panel.grid.minor=element_blank(),axis.title=element_text(face="bold"))
}
round_data <- function(d,digits=3) {
  d <- as.data.frame(d)
  d[] <- lapply(d,function(x) if(is.numeric(x)) round(x,digits) else x)
  d
}
tab_dt <- function(title,id) tabPanel(title,br(),DTOutput(id))
tab_plot <- function(title,id,height=500) tabPanel(title,br(),plotOutput(id,height=paste0(height,"px")))
tab_text <- function(title,id) tabPanel(title,br(),verbatimTextOutput(id))
default_mapping <- function(items,k) {
  counts <- rep(length(items)%/%k,k)
  if(length(items)%%k>0) counts[seq_len(length(items)%%k)] <- counts[seq_len(length(items)%%k)]+1
  data.frame(Item=items,Factor=rep(paste0("F",seq_len(k)),counts))
}
make_model <- function(mapping) {
  paste(vapply(unique(mapping$Factor),function(f) paste0(f," =~ ",paste(mapping$Item[mapping$Factor==f],collapse=" + ")),character(1)),collapse="\n")
}
check_mapping <- function(mapping,k) {
  if(anyDuplicated(mapping$Item)) stop("Nama butir duplikat.")
  counts <- table(factor(mapping$Factor,levels=paste0("F",seq_len(k))))
  if(any(counts<3)) stop("Setiap faktor harus memiliki minimal tiga butir.")
}
# ============================================================
# 3. SIMULASI DATA DIKOTOMUS DAN POLITOMUS
# ============================================================
simulate_data <- function(mapping,N=200,ncat=4,rho=.3,loading=.7,loading_sd=.05,prop=.5,bias_items=NULL,dl=0,dt=0,dr=0,dm=0,v2=1,seed=1234) {
  set.seed(seed)
  items <- mapping$Item
  factors <- unique(mapping$Factor)
  k <- length(factors)
  J <- length(items)
  n1 <- round(N*prop)
  n2 <- N-n1
  if(min(n1,n2)<20) stop("Jumlah responden per kelompok terlalu kecil.")
  S <- matrix(rho,k,k)
  diag(S) <- 1
  a1 <- pmin(.95,pmax(.2,rnorm(J,loading,loading_sd)))
  a2 <- a1
  e1 <- e2 <- 1-a1^2
  idx <- which(items%in%bias_items)
  a2[idx] <- pmin(.99,pmax(.05,a2[idx]+dl))
  e2[idx] <- e1[idx]*exp(dr)
  th1 <- matrix(rep(qnorm(seq_len(ncat-1)/ncat),each=J),J,ncat-1)
  th1 <- sweep(th1,1,rnorm(J,0,.15),"+")
  th2 <- th1
  th2[idx,] <- th1[idx,,drop=FALSE]+dt
  eta1 <- MASS::mvrnorm(n1,rep(0,k),S)
  eta2 <- MASS::mvrnorm(n2,rep(dm,k),S*v2)
  generate <- function(eta,a,e,th,g) {
    Y <- sapply(seq_len(J),function(j) {
      y <- a[j]*eta[,match(mapping$Factor[j],factors)]+rnorm(nrow(eta),0,sqrt(e[j]))
      findInterval(y,th[j,])
    })
    colnames(Y) <- items
    data.frame(group=g,Y,check.names=FALSE)
  }
  d <- rbind(generate(eta1,a1,e1,th1,"Group1"),generate(eta2,a2,e2,th2,"Group2"))
  pop <- data.frame(Item=items,Factor=mapping$Factor,Loading_G1=a1,Loading_G2=a2,Delta_Loading=a2-a1,Residual_G1=e1,Residual_G2=e2,Noninvariance=items%in%bias_items)
  for(i in seq_len(ncat-1)) {
    pop[[paste0("Threshold",i,"_G1")]] <- th1[,i]
    pop[[paste0("Threshold",i,"_G2")]] <- th2[,i]
  }
  list(data=d,population=pop,mapping=mapping,ncat=ncat,model=make_model(mapping))
}
# ============================================================
# 4. VALIDASI DATA
# ============================================================
prepare_data <- function(d,items,group_col,ncat,coding=0) {
  d <- as.data.frame(d[,c(group_col,items),drop=FALSE])
  names(d)[1] <- "group"
  n0 <- nrow(d)
  d$group <- factor(d$group)
  for(j in items) {
    old <- d[[j]]
    x <- suppressWarnings(as.numeric(as.character(old)))
    if(any(!is.na(old)&is.na(x))) stop(paste("Respons bukan numerik:",j))
    x <- x-coding
    if(any(!x[!is.na(x)]%in%0:(ncat-1))) stop(paste("Kategori tidak valid:",j))
    d[[j]] <- ordered(x,levels=0:(ncat-1))
  }
  d <- d[complete.cases(d),,drop=FALSE]
  d$group <- droplevels(d$group)
  if(nlevels(d$group)<2) stop("Minimal dua kelompok.")
  if(any(table(d$group)<20)) stop("Minimal 20 responden per kelompok.")
  for(g in levels(d$group)) {
    for(j in items) {
      freq <- table(d[d$group==g,j]); if(any(freq==0)) stop(paste("Kategori kosong:",j,"pada",g,"| kategori asli:",paste(as.numeric(names(freq)[freq==0])+coding,collapse=", "),". Lihat Diagnosis Kategori Upload."))
    }
  }
  attr(d,"removed") <- n0-nrow(d)
  d
}
# ============================================================
# 5. TAHAPAN MEASUREMENT INVARIANCE
# ============================================================
mi_stages <- function(ncat,strict=TRUE,structural=TRUE) {
  base <- c("thresholds","loadings","intercepts")
  if(ncat==2) {
    stages <- list(Configural=character(0),Scalar_Joint=base)
  } else if(ncat==3) {
    stages <- list(Configural=character(0),Metric=c("thresholds","loadings"),Scalar=base)
  } else {
    stages <- list(Configural=character(0),Threshold="thresholds",Metric=c("thresholds","loadings"),Scalar=base)
  }
  current <- base
  if(strict&&ncat>2) {
    current <- c(current,"residuals")
    stages$Strict <- current
  }
  if(structural) {
    current <- c(current,"lv.variances","lv.covariances")
    stages$Factor_Variance_Covariance <- current
    stages$Factor_Mean <- c(current,"means")
  }
  stages
}
# ============================================================
# 6. ESTIMASI MULTIGROUP CFA
# ============================================================
fit_model <- function(model,d,items,equal) {
  warnings <- character(0)
  result <- tryCatch(withCallingHandlers({
    syntax <- semTools::measEq.syntax(configural.model=model,data=d,ordered=items,group="group",parameterization="theta",ID.fac="std.lv",ID.cat="Wu.Estabrook.2016",group.equal=equal)
    fit <- lavaan::cfa(as.character(syntax),data=d,group="group",ordered=items,estimator="WLSMV",parameterization="theta",meanstructure=TRUE)
    conv <- isTRUE(lavInspect(fit,"converged"))
    admissible <- conv&&isTRUE(lavInspect(fit,"post.check"))
    list(fit=fit,syntax=as.character(syntax),converged=conv,admissible=admissible,error="")
  },warning=function(w) {
    warnings <<- c(warnings,conditionMessage(w))
    invokeRestart("muffleWarning")
  }),error=function(e) list(fit=NULL,syntax="",converged=FALSE,admissible=FALSE,error=conditionMessage(e)))
  result$warnings <- paste(unique(warnings),collapse=" | ")
  result
}
# ============================================================
# 7. FIT INDICES
# ============================================================
extract_fit <- function(fit,name) {
  indices <- c("chisq","df","pvalue","chisq.scaled","df.scaled","pvalue.scaled","cfi","tli","rmsea","srmr","rni","rfi","ifi","gfi","cfi.robust","tli.robust","rmsea.robust","cfi.scaled","tli.scaled","rmsea.scaled","rmsea.ci.lower.robust","rmsea.ci.upper.robust","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","npar")
  x <- tryCatch(fitMeasures(fit),error=function(e) numeric(0))
  out <- setNames(rep(NA_real_,length(indices)),indices)
  available <- intersect(names(x),indices)
  out[available] <- x[available]
  data.frame(Model=name,as.list(out),check.names=FALSE)
}
main_fit_table <- function(d) {
  if(!nrow(d)) return(data.frame())
  robust <- all(is.finite(d$cfi.robust)&is.finite(d$tli.robust)&is.finite(d$rmsea.robust))
  scaled <- all(is.finite(d$cfi.scaled)&is.finite(d$tli.scaled)&is.finite(d$rmsea.scaled))
  family <- if(robust) "robust" else if(scaled) "scaled" else "standard"
  suffix <- if(family=="standard") "" else paste0(".",family)
  get <- function(x) d[[paste0(x,suffix)]]
  data.frame(Model=d$Model,Index_Family=family,ChiSquare=d$chisq.scaled,DF=d$df.scaled,P_Value=d$pvalue.scaled,CFI=get("cfi"),TLI=get("tli"),RMSEA=get("rmsea"),SRMR=d$srmr,RNI=d$rni,RFI=d$rfi,IFI=d$ifi,GFI=d$gfi)
}
# ============================================================
# 8. CHI-SQUARE DIFFERENCE DAN DELTA FIT
# ============================================================
compare_models <- function(fits,d,settings) {
  d <- main_fit_table(d)
  if(nrow(d)<2) return(data.frame())
  bind_rows(lapply(2:nrow(d),function(i) {
    prev <- d$Model[i-1]
    curr <- d$Model[i]
    dc <- d$CFI[i]-d$CFI[i-1]
    dr <- d$RMSEA[i]-d$RMSEA[i-1]
    ds <- d$SRMR[i]-d$SRMR[i-1]
    dt <- d$TLI[i]-d$TLI[i-1]
    cutoff <- if(curr=="Metric") settings$srmr_metric else settings$srmr_scalar
    df <- d$DF[i]-d$DF[i-1]
    msg <- ""
    lrt <- tryCatch(lavaan::lavTestLRT(fits[[prev]]$fit,fits[[curr]]$fit,method="satorra.2000",A.method="delta",scaled.shifted=TRUE),error=function(e) {msg <<- conditionMessage(e); NULL})
    last_value <- function(nm) if(is.null(lrt)||!nm%in%names(lrt)) NA_real_ else as.numeric(tail(lrt[[nm]],1))
    valid <- all(is.finite(c(dc,dr,ds,df)))&&df>0
    pass <- valid&&dc>=-settings$cfi&&dr<=settings$rmsea&&ds<=cutoff
    decision <- if(!valid) "Tidak dapat dievaluasi" else if(pass) "Memenuhi" else "Tidak memenuhi"
    data.frame(Previous_Model=prev,Current_Model=curr,Index_Family=d$Index_Family[i],Delta_CFI=dc,Delta_TLI=dt,Delta_RMSEA=dr,Delta_SRMR=ds,SRMR_Cutoff=cutoff,Delta_ChiSquare=last_value("Chisq diff"),Delta_DF=df,P_Value=last_value("Pr(>Chisq)"),Decision=decision,LRT_Message=msg)
  }))
}
# ============================================================
# 9. STATUS MODEL DAN REKOMENDASI INVARIANSI
# ============================================================
status_table <- function(result) {
  bind_rows(lapply(names(result$stages),function(nm) {
    x <- result$fits[[nm]]
    data.frame(Model=nm,Estimated=!is.null(x),Converged=if(is.null(x)) NA else x$converged,Admissible=if(is.null(x)) NA else x$admissible,Error=if(is.null(x)) "Belum diestimasi" else x$error,Warnings=if(is.null(x)) "" else x$warnings)
  }))
}
recommend_norm <- function(result) {
  if(is.null(result)||!nrow(result$fit)) return(list(type="group",model=NA_character_,common=FALSE,reason="Belum ada hasil invariansi yang layak."))
  d <- main_fit_table(result$fit)
  cfg <- d[1,]
  cfg_ok <- all(is.finite(c(cfg$CFI,cfg$TLI,cfg$RMSEA,cfg$SRMR)))&&cfg$CFI>=.90&&cfg$TLI>=.90&&cfg$RMSEA<=.08&&cfg$SRMR<=.08
  if(!cfg_ok) return(list(type="group",model=NA_character_,common=FALSE,reason="Configural belum memenuhi pedoman fit. Norma hanya bersifat deskriptif."))
  passed <- "Configural"
  cmp <- result$comparison
  if(nrow(cmp)) {
    for(i in seq_len(nrow(cmp))) {
      if(cmp$Decision[i]!="Memenuhi") break
      passed <- c(passed,cmp$Current_Model[i])
    }
  }
  last <- tail(passed,1)
  common <- any(c("Scalar","Scalar_Joint")%in%passed)
  if(!common) return(list(type="group",model=last,common=FALSE,reason="Scalar belum didukung. Gunakan norma lokal kelompok; skor laten belum tentu ekuivalen."))
  if("Strict"%in%names(result$stages)&&!"Strict"%in%passed) return(list(type="group",model=last,common=TRUE,reason="Scalar didukung, tetapi kesetaraan residual belum didukung."))
  structural <- intersect(c("Factor_Variance_Covariance","Factor_Mean"),names(result$stages))
  if(length(structural)&&!all(structural%in%passed)) return(list(type="group",model=last,common=TRUE,reason="Kesetaraan distribusi laten belum didukung. Norma kelompok dapat dipertimbangkan."))
  list(type="pooled",model=last,common=TRUE,reason="Invariansi yang diuji didukung. Norma gabungan dapat dipertimbangkan sesuai populasi acuan.")
}
# ============================================================
# 10. PARAMETER DAN DIAGRAM CFA
# ============================================================
get_parameters <- function(fit) {
  d <- parameterEstimates(fit,standardized=TRUE,ci=TRUE)
  groups <- lavInspect(fit,"group.label")
  d$Group <- ifelse(d$group>0,groups[pmax(1,d$group)],"All")
  d
}
draw_model <- function(mapping) {
  factors <- unique(mapping$Factor)
  nodes <- paste0(factors,' [shape=ellipse,style=filled,fillcolor="#D6EAF8"];',collapse="\n")
  items <- paste0('"',mapping$Item,'" [shape=box];',collapse="\n")
  edges <- paste0(mapping$Factor,' -> "',mapping$Item,'";',collapse="\n")
  cor <- if(length(factors)>1) {
    p <- combn(factors,2)
    paste0(p[1,]," -> ",p[2,]," [dir=both,style=dashed,constraint=false];",collapse="\n")
  } else ""
  grViz(paste("digraph CFA { graph [rankdir=LR]; node [fontname=Arial];",nodes,items,edges,cor,"}"))
}
# ============================================================
# 11. FUNGSI NORMA DAN SKALA SKOR
# ============================================================
scale_choices <- c("Z-Score"="Z","T-Score (50,10)"="T","IQ Metric (100,15)"="IQ","CEEB (500,100)"="CEEB","Standard Score (100,10)"="Standard","Scaled Score (10,3)"="Scaled","Stanine"="Stanine","Sten"="Sten","Percentile"="Percentile","Custom Scale"="Custom")
transform_score <- function(z,scale,percentile=100*pnorm(z),mu=100,sigma=15) {
  switch(scale,Z=z,T=50+10*z,IQ=100+15*z,CEEB=500+100*z,Standard=100+10*z,Scaled=10+3*z,Stanine=pmin(9,pmax(1,floor(5.5+2*z))),Sten=pmin(10,pmax(1,floor(6+2*z))),Percentile=percentile,Custom=mu+sigma*z)
}
make_norm <- function(scores,max_score,group="Gabungan",theta=NULL,method="linear",scale="CEEB",mu=100,sigma=15) {
  raw <- 0:max_score
  N <- length(scores)
  freq <- tabulate(scores+1,nbins=max_score+1)
  percent <- 100*freq/N
  cumulative <- cumsum(percent)
  percentile <- cumulative-percent/2
  s <- sd(scores)
  z_linear <- if(is.finite(s)&&s>0) (raw-mean(scores))/s else rep(NA_real_,length(raw))
  z_normal <- if(is.finite(s)&&s>0) qnorm(pmin(1-.5/N,pmax(.5/N,percentile/100))) else rep(NA_real_,length(raw))
  z <- if(method=="linear") z_linear else z_normal
  if(is.null(theta)) theta <- rep(NA_real_,N)
  theta_values <- lapply(raw,function(r) theta[scores==r&is.finite(theta)])
  theta_mean <- vapply(theta_values,function(x) if(length(x)) mean(x) else NA_real_,numeric(1))
  theta_sd <- vapply(theta_values,function(x) if(length(x)>1) sd(x) else NA_real_,numeric(1))
  out <- data.frame(Group=group,Raw_Score=raw,Percent_Max_Score=100*raw/max_score,Frequency=freq,Percent_Respondents=percent,Cumulative_Percent=cumulative,Percentile=percentile,Z_Linear=z_linear,Z_Normalized=z_normal,Z_Score=z,Theta_CFA=theta_mean,SD_Theta_CFA=theta_sd,N_Theta=lengths(theta_values),Scaled_Score=transform_score(z,scale,percentile,mu,sigma),Status=ifelse(freq>0,"Observed","Unobserved"))
  out
}
all_scales <- function(d,mu=100,sigma=15) {
  z <- d$Z_Score
  data.frame(Group=d$Group,Raw_Score=d$Raw_Score,Frequency=d$Frequency,Percent_Respondents=d$Percent_Respondents,Cumulative_Percent=d$Cumulative_Percent,Percentile=d$Percentile,Theta_CFA=d$Theta_CFA,Z_Score=z,T_Score=50+10*z,IQ=100+15*z,CEEB=500+100*z,Standard=100+10*z,Scaled=10+3*z,Stanine=transform_score(z,"Stanine"),Sten=transform_score(z,"Sten"),Custom=mu+sigma*z,Status=d$Status)
}
# ============================================================
# 12. USER INTERFACE
# ============================================================
ui <- dashboardPage(
  skin="blue",
  dashboardHeader(title="Measurement Invariance",titleWidth=300),
  dashboardSidebar(width=300,
    sidebarMenu(id="menu",
      menuItem("Desain Simulasi",tabName="simulation",icon=icon("database")),
      menuItem("Measurement Invariance",tabName="invariance",icon=icon("balance-scale")),
      menuItem("Diagnosis Parameter",tabName="diagnosis",icon=icon("chart-bar")),
      menuItem("Norming & Conversion",tabName="norming",icon=icon("calculator")),
      menuItem("Laporan",tabName="report",icon=icon("file"))
    ),
    div(style="padding:12px;",
      h4("SUMBER DATA"),
      radioButtons("source","Sumber Data",c("Simulasi"="simulation","Upload CSV/XLSX"="upload")),
      # ------------------------------------------------------
      # INPUT DATA SIMULASI
      # ------------------------------------------------------
      conditionalPanel("input.source=='simulation'",
        radioButtons("response_type","Jenis Respons",c("Dikotomus"="binary","Politomus"="ordinal"),selected="ordinal"),
        conditionalPanel("input.response_type=='ordinal'",numericInput("ncat","Jumlah Kategori",4,min=3,max=7)),
        numericInput("N","Jumlah Responden Total",200,min=100,max=20000,step=100),
        numericInput("nitems","Jumlah Butir",15,min=3,max=60),
        sliderInput("prop","Proporsi Group 1",.3,.7,.5,step=.05),
        sliderInput("rho","Korelasi Antarfaktor",0,.8,.3,step=.1),
        sliderInput("loading","Population Factor Loading",.3,.9,.7,step=.05),
        sliderInput("loading_sd","SD Factor Loading",0,.2,.05,step=.01),
        numericInput("seed","Random Seed",1234)
      ),
      # ------------------------------------------------------
      # INPUT DATA EMPIRIS
      # ------------------------------------------------------
      conditionalPanel("input.source=='upload'",
        fileInput("file","Upload Data",accept=c(".csv",".xlsx")),
        uiOutput("upload_group_ui"),
        uiOutput("upload_items_ui"),
        uiOutput("category_detection_ui"),
        checkboxInput("override_category","Atur kategori secara manual",FALSE),
        conditionalPanel("input.override_category==true",
          numericInput("manual_ncat","Jumlah Kategori",4,min=2,max=20),
          radioButtons("manual_coding","Skor Awal",c("0"="0","1"="1"),inline=TRUE)
        )
      ),
      # ------------------------------------------------------
      # PENGATURAN MODEL
      # ------------------------------------------------------
      numericInput("nfactors","Jumlah Faktor",3,min=1,max=10),
      actionButton("generate","Proses Data",class="btn-primary",width="100%"),
      hr(),h4("UJI INVARIANSI"),
      checkboxInput("strict","Strict Invariance",TRUE),
      checkboxInput("structural","Structural Invariance",TRUE),
      checkboxInput("stop_failure","Berhenti jika invariansi tidak terpenuhi",FALSE),
      actionButton("run","Jalankan Analisis",class="btn-success",icon=icon("play"),width="100%")
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML(".content-wrapper{background:#f4f6f9}.sidebar .form-group{color:#eee}.sidebar h4{color:white}.report{background:white;padding:25px;overflow-x:auto}.report table{border-collapse:collapse;width:100%}.report th,.report td{padding:6px;border-bottom:1px solid #ddd}"))),
    tabItems(
      # MENU 1: DESAIN SIMULASI
      tabItem(tabName="simulation",h2("Desain Simulasi"),
        fluidRow(valueBoxOutput("vb_n",width=3),valueBoxOutput("vb_items",width=3),valueBoxOutput("vb_factors",width=3),valueBoxOutput("vb_groups",width=3)),
        fluidRow(
          box(title="Pemetaan Butir",width=4,status="primary",solidHeader=TRUE,actionButton("reset_mapping","Reset Pemetaan"),br(),br(),uiOutput("mapping_ui"),helpText("Klik Proses Data setelah mengubah pemetaan.")),
          box(title="Desain dan Data",width=8,status="primary",solidHeader=TRUE,
            tabsetPanel(
              tabPanel("1. Noninvariance",br(),conditionalPanel("input.source=='simulation'",uiOutput("bias_items_ui"),
                sliderInput("dl","Perubahan Factor Loading G2",-.5,.5,0,step=.05),sliderInput("dt","Perubahan Threshold G2",-1.5,1.5,0,step=.1),
                sliderInput("dr","Perubahan Log Residual Variance",-1,1,0,step=.1),sliderInput("dm","Perbedaan Latent Mean",-1.5,1.5,0,step=.1),
                sliderInput("v2","Varians Faktor Group 2",.5,2,1,step=.1),helpText("Loading, threshold, dan residual hanya diubah pada butir terpilih."))),
              tab_dt("2. Pemetaan","mapping_table"),tab_text("3. Syntax CFA","model_syntax"),tabPanel("4. Diagram",br(),grVizOutput("diagram",height="600px")),
              tab_dt("5. Dataset","dataset"),tab_dt("6. Parameter Populasi","population"),tab_dt("7. Statistik Kelompok","group_stats"),
              tab_plot("8. Distribusi Respons","response_plot",600),tab_plot("9. Skor Total","total_plot"),tab_dt("10. Frekuensi Kategori","category_table"),tab_dt("11. Diagnosis Kategori Upload","category_diagnostics")
            )
          )
        )
      ),
      # -------------------------------------------------------
      # MENU 2: MEASUREMENT INVARIANCE
      # -------------------------------------------------------
      tabItem(tabName="invariance",h2("Measurement Invariance Test"),
        fluidRow(valueBoxOutput("vb_models",width=3),valueBoxOutput("vb_converged",width=3),valueBoxOutput("vb_cfi",width=3),valueBoxOutput("vb_last",width=3)),
        fluidRow(
          box(title="Kriteria Evaluasi",width=3,status="primary",solidHeader=TRUE,
            numericInput("cfi_cutoff","Maksimum Penurunan CFI",.010,min=0,step=.005),
            numericInput("rmsea_cutoff","Maksimum Kenaikan RMSEA",.015,min=0,step=.005),
            numericInput("srmr_metric","Delta SRMR Metric",.030,min=0,step=.005),
            numericInput("srmr_scalar","Delta SRMR Tahap Lain",.010,min=0,step=.005),
            hr(),verbatimTextOutput("analysis_status")
          ),
          box(title="Hasil Invariansi",width=9,status="success",solidHeader=TRUE,
            tabsetPanel(
              tabPanel("1. Rangkuman Hasil",br(),
                h3("Fit Indices"),tableOutput("summary_fit"),hr(),
                h3("Perbandingan Model"),tableOutput("summary_comparison"),hr(),
                h3("Status Estimasi"),tableOutput("summary_status"),hr(),
                h3("Kesimpulan"),uiOutput("decision")
              ),
              tab_dt("2. Tahapan Model","stage_table"),
              tab_dt("3. Fit Indices","fit_table"),
              tab_dt("4. Perbandingan Model","comparison_table"),
              tab_dt("5. Chi-Square Difference","lrt_table"),
              tab_plot("6. Plot Fit","fit_plot",600),
              tab_plot("7. Plot Delta","delta_plot",600),
              tab_dt("8. Fit Lengkap","full_fit"),
              tab_dt("9. Status Estimasi","status_table")
            )
          )
        )
      ),
      # -------------------------------------------------------
      # MENU 3: DIAGNOSIS PARAMETER
      # -------------------------------------------------------
      tabItem(tabName="diagnosis",h2("Diagnosis Parameter"),
        fluidRow(
          box(title="Pilihan Model",width=3,status="primary",solidHeader=TRUE,uiOutput("diagnostic_model_ui")),
          box(title="Parameter Model",width=9,status="primary",solidHeader=TRUE,
            tabsetPanel(
              tab_dt("1. Factor Loading","loading_table"),
              tab_plot("2. Factor Loading Plot","loading_plot",600),
              tab_dt("3. Threshold","threshold_table"),
              tab_plot("4. Threshold Plot","threshold_plot",600),
              tab_dt("5. Intercept","intercept_table"),
              tab_dt("6. Residual Variance","residual_table"),
              tab_dt("7. Korelasi Faktor","factor_cor"),
              tab_dt("8. Latent Mean","latent_mean"),
              tab_dt("9. Latent Variance","latent_variance"),
              tab_dt("10. Reliabilitas","reliability"),
              tab_dt("11. Modification Indices","mi"),
              tab_dt("12. Score Test","score_test"),
              tab_dt("13. Parameter Lengkap","parameters"),
              tab_text("14. Syntax Model","fitted_syntax"),
              tab_text("15. Output Lavaan","lavaan_output")
            )
          )
        )
      ),
      # -------------------------------------------------------
      # MENU 4: NORMING
      # -------------------------------------------------------
      tabItem(tabName="norming",h2("Norming and Score Conversion"),
        fluidRow(valueBoxOutput("vb_norm_type",width=3),valueBoxOutput("vb_norm_n",width=3),valueBoxOutput("vb_norm_mean",width=3),valueBoxOutput("vb_norm_sd",width=3)),
        fluidRow(
          box(title="Pengaturan Norma",width=3,status="primary",solidHeader=TRUE,
            radioButtons("norm_type","Jenis Norma",c("Otomatis"="automatic","Gabungan"="pooled","Per Kelompok"="group")),
            uiOutput("norm_factor_ui"),uiOutput("norm_group_ui"),
            selectInput("norm_method","Standardisasi",c("Linear Standard Score"="linear","Normalized Standard Score"="normalized")),
            selectInput("norm_scale","Skala Skor",scale_choices,selected="CEEB"),
            conditionalPanel("input.norm_scale=='Custom'",numericInput("norm_mu","Mean Skala",100),numericInput("norm_sigma","SD Skala",15,min=.1)),
            checkboxInput("observed_only","Hanya skor teramati",FALSE),
            sliderInput("norm_digits","Jumlah Desimal",0,4,2),
            hr(),uiOutput("norm_recommendation")
          ),
          box(title="Hasil Pembentukan Norma",width=9,status="success",solidHeader=TRUE,
            tabsetPanel(
              tabPanel("1. Rangkuman",br(),h3("Dasar Pembentukan Norma"),uiOutput("norm_decision"),hr(),h3("Statistik Skor"),tableOutput("norm_statistics"),hr(),h3("Diagnosis Invariansi"),tableOutput("norm_diagnosis")),
              tab_dt("2. Tabel Norma","norm_table"),
              tab_dt("3. Semua Skala","all_scales"),
              tab_dt("4. Norma Gabungan","pooled_norm"),
              tab_dt("5. Norma per Kelompok","group_norm"),
              tab_plot("6. Distribusi Skor","norm_distribution"),
              tab_plot("7. Distribusi Kumulatif","norm_cumulative"),
              tab_plot("8. Konversi Skor","norm_conversion"),
              tab_plot("9. Perbandingan Norma","norm_comparison"),
              tabPanel("10. Theta CFA",br(),plotOutput("theta_plot",height="500px"),helpText("Theta CFA berbasis probit, bukan logit Rasch/PCM. Pilih skor per faktor.")),
              tab_dt("11. Perbedaan Threshold","threshold_difference"),
              tab_dt("12. Perbedaan Factor Loading","loading_difference"),
              tab_dt("13. Skor Individual","individual_scores")
            )
          )
        )
      ),
      # -------------------------------------------------------
      # MENU 5: LAPORAN
      # -------------------------------------------------------
      tabItem(tabName="report",h2("Laporan Analisis"),
        fluidRow(
          box(title="Ekspor Laporan",width=3,status="primary",solidHeader=TRUE,
            downloadButton("download_md","Unduh Markdown"),br(),br(),
            downloadButton("download_html","Unduh HTML"),br(),br(),
            downloadButton("download_word","Unduh Word"),
            helpText("Word menggunakan officer tanpa flextable.")
          ),
          box(title="Laporan",width=9,status="success",solidHeader=TRUE,
            tabsetPanel(tabPanel("HTML Preview",br(),uiOutput("report_preview")),tab_text("Markdown Source","report_text"))
          )
        )
      )
    )
  )
)
# ============================================================
# 13. SERVER: REACTIVE VALUES DAN DATA INPUT
# ============================================================
server <- function(input,output,session) {
  data_rv <- reactiveVal(NULL)
  analysis_rv <- reactiveVal(NULL)
  status_rv <- reactiveVal("Analisis belum dijalankan.")
  uploaded <- reactive({
    req(input$file)
    ext <- tolower(tools::file_ext(input$file$name))
    d <- if(ext=="xlsx") readxl::read_excel(input$file$datapath) else read.csv(input$file$datapath,check.names=FALSE)
    d <- as.data.frame(d)
    names(d) <- make.names(names(d),unique=TRUE)
    d
  })
  output$upload_group_ui <- renderUI({
    d <- uploaded()
    g <- intersect(c("group","Group","kelompok","Kelompok"),names(d))
    selectInput("upload_group","Variabel Kelompok",names(d),selected=if(length(g)) g[1] else names(d)[1])
  })
  output$upload_items_ui <- renderUI({
    req(input$upload_group)
    choices <- setdiff(names(uploaded()),c(input$upload_group,"ID","id","RID"))
    selectizeInput("upload_items","Pilih Butir",choices,selected=choices,multiple=TRUE)
  })
  # ============================================================
# DETEKSI KATEGORI OTOMATIS
# ============================================================
detected_category <- reactive({
  req(input$source=="upload",input$upload_items)
  detect_categories(uploaded(),input$upload_items)
})
output$category_detection_ui <- renderUI({
  d <- detected_category()
  tagList(
    div(style="background:#eaf2f8;color:#243447;padding:12px;border-radius:5px;",
      h4("Deteksi Otomatis",style="color:#243447;"),
      p(tags$b("Jenis Respons: "),d$type),
      p(tags$b("Jumlah Kategori: "),d$ncat),
      p(tags$b("Skor Awal: "),d$start),
      p(tags$b("Skor Akhir: "),d$end),
      p(tags$b("Kategori Teramati: "),paste(d$values,collapse=", ")),
      p(tags$b("Skor Analisis: "),paste0("0-",d$ncat-1)),
      if(length(d$missing)) p(style="color:red;",paste("Kategori tidak teramati:",paste(d$missing,collapse=", ")))
    )
  )
})
category_settings <- reactive({
  if(input$source=="simulation") {
    return(list(ncat=if(input$response_type=="binary") 2 else input$ncat,start=0))
  }
  if(isTRUE(input$override_category)) {
    return(list(ncat=input$manual_ncat,start=as.numeric(input$manual_coding)))
  }
  detected_category()
})
  items <- reactive({
    if(input$source=="simulation") paste0("x",seq_len(input$nitems)) else {req(input$upload_items);input$upload_items}
  })
  base_mapping <- reactive({
    validate(need(length(items())>=3*input$nfactors,"Minimal tiga butir per faktor."))
    validate(need(!any(items()%in%paste0("F",seq_len(input$nfactors))),"Nama butir dan faktor tidak boleh sama."))
    default_mapping(items(),input$nfactors)
  })
  output$mapping_ui <- renderUI({
    d <- base_mapping()
    input$reset_mapping
    tagList(lapply(seq_len(nrow(d)),function(i) fluidRow(column(4,tags$b(d$Item[i])),column(8,selectInput(paste0("map_",i),NULL,paste0("F",seq_len(input$nfactors)),selected=d$Factor[i],selectize=FALSE)))))
  })
  mapping <- reactive({
    d <- base_mapping()
    for(i in seq_len(nrow(d))) {
      v <- input[[paste0("map_",i)]]
      if(!is.null(v)&&v%in%paste0("F",seq_len(input$nfactors))) d$Factor[i] <- v
    }
    d
  })
  outputOptions(output,"mapping_ui",suspendWhenHidden=FALSE)
  output$mapping_table <- renderDT(make_dt(mapping()))
  output$model_syntax <- renderText(make_model(mapping()))
  output$diagram <- renderGrViz(draw_model(mapping()))
  output$bias_items_ui <- renderUI(selectizeInput("bias_items","Butir Noninvariance",items(),multiple=TRUE))
# ============================================================
# 14. SERVER: PROSES DATA
# ============================================================
observeEvent(input$generate,{
  data_rv(NULL); analysis_rv(NULL)
  tryCatch({
    m <- mapping()
    check_mapping(m,input$nfactors)
    cat <- category_settings()
    ncat <- cat$ncat
    coding <- cat$start
    if(input$source=="simulation") {
      r <- simulate_data(m,input$N,ncat,input$rho,input$loading,input$loading_sd,input$prop,input$bias_items,input$dl,input$dt,input$dr,input$dm,input$v2,input$seed)
      r$prepared <- prepare_data(r$data,m$Item,"group",ncat,0)
    } else {
      r <- list(data=uploaded(),population=NULL,mapping=m,ncat=ncat,model=make_model(m))
      r$prepared <- prepare_data(r$data,m$Item,input$upload_group,ncat,coding)
    }
    r$coding <- coding
    data_rv(r)
    analysis_rv(NULL)
    status_rv(paste("Data siap. N =",nrow(r$prepared),"| Kategori =",ncat,"| Skor awal =",coding,"| Missing dihapus =",attr(r$prepared,"removed")))
    showNotification("Data berhasil diproses.",type="message")
  },error=function(e) showNotification(conditionMessage(e),type="error",duration=12))
})
  observeEvent(TRUE,{
    tryCatch({
      m <- default_mapping(paste0("x",1:15),3)
      r <- simulate_data(m)
      r$prepared <- prepare_data(r$data,m$Item,"group",4)
      data_rv(r)
      status_rv("Data simulasi default siap dianalisis.")
    },error=function(e) status_rv(conditionMessage(e)))
  },once=TRUE)
  active_data <- reactive({req(data_rv());data_rv()$prepared})
  active_mapping <- reactive({req(data_rv());data_rv()$mapping})
  numeric_data <- reactive({
    d <- active_data()
    d[active_mapping()$Item] <- lapply(d[active_mapping()$Item],function(x) as.numeric(x)-1)
    d
  })
  total_data <- reactive({
    d <- numeric_data()
    d$Total <- rowSums(d[,active_mapping()$Item,drop=FALSE])
    d
  })
  group_stats <- reactive(total_data()%>%group_by(group)%>%summarise(N=n(),Mean=mean(Total),SD=sd(Total),Min=min(Total),Max=max(Total),.groups="drop"))
  category_data <- reactive(numeric_data()%>%pivot_longer(all_of(active_mapping()$Item),names_to="Item",values_to="Category")%>%count(group,Item,Category,name="Frequency")%>%group_by(group,Item)%>%mutate(Percent=100*Frequency/sum(Frequency))%>%ungroup())
  output$vb_n <- renderValueBox(valueBox(nrow(active_data()),"Responden",icon=icon("users"),color="blue"))
  output$vb_items <- renderValueBox(valueBox(nrow(active_mapping()),"Butir",icon=icon("list"),color="aqua"))
  output$vb_factors <- renderValueBox(valueBox(length(unique(active_mapping()$Factor)),"Faktor",icon=icon("sitemap"),color="green"))
  output$vb_groups <- renderValueBox(valueBox(nlevels(active_data()$group),"Kelompok",icon=icon("users"),color="purple"))
  output$category_diagnostics <- renderDT({
    req(input$source=="upload",input$upload_items,input$upload_group)
    d <- uploaded(); cs <- category_settings(); lev <- seq(cs$start,length.out=cs$ncat)
    g <- factor(d[[input$upload_group]])
    tab <- bind_rows(lapply(input$upload_items,function(j) {
      t <- as.data.frame(table(Group=g,Category=factor(d[[j]],levels=lev)))
      data.frame(Item=j,t,Status=ifelse(t$Freq==0,"Kosong",ifelse(t$Freq<5,"Rendah","OK")))
    }))
    make_dt(tab)
  })
  output$dataset <- renderDT(make_dt(numeric_data()))
  output$population <- renderDT({req(data_rv());validate(need(!is.null(data_rv()$population),"Hanya untuk data simulasi."));make_dt(data_rv()$population)})
  output$group_stats <- renderDT(make_dt(group_stats()))
  output$category_table <- renderDT(make_dt(category_data()))
  output$response_plot <- renderPlot({
    ggplot(category_data(),aes(Item,Percent,fill=factor(Category)))+geom_col()+facet_wrap(~group,ncol=1)+labs(title="Distribusi Respons",y="Persentase",fill="Kategori")+theme_mi()
  })
  output$total_plot <- renderPlot({
    ggplot(total_data(),aes(Total,fill=group))+geom_histogram(binwidth=1,position="identity",alpha=.45)+labs(title="Distribusi Skor Total",x="Skor Total",y="Frekuensi")+theme_mi()
  })
  # ==========================================================
  # 15. SERVER: UJI MEASUREMENT INVARIANCE
  # ==========================================================
  observeEvent(input$run,{
    req(data_rv())
    analysis_rv(NULL)
    tryCatch({
      r <- data_rv()
      stages <- mi_stages(r$ncat,input$strict,input$structural)
      settings <- list(cfi=input$cfi_cutoff,rmsea=input$rmsea_cutoff,srmr_metric=input$srmr_metric,srmr_scalar=input$srmr_scalar)
      fits <- list()
      ft <- cmp <- data.frame()
      reason <- "Seluruh tahapan berhasil diestimasi."
      withProgress(message="Measurement Invariance",value=0,{
        for(i in seq_along(stages)) {
          nm <- names(stages)[i]
          setProgress((i-1)/length(stages),detail=nm)
          x <- fit_model(r$model,r$prepared,r$mapping$Item,stages[[i]])
          fits[[nm]] <- x
          if(!x$converged||!x$admissible) {
            reason <- paste(nm,"tidak konvergen atau tidak admissible.",x$error)
            break
          }
          ft <- bind_rows(ft,extract_fit(x$fit,nm))
          cmp <- compare_models(fits,ft,settings)
          if(input$stop_failure&&nrow(cmp)&&tail(cmp$Decision,1)!="Memenuhi") {
            reason <- paste("Analisis dihentikan pada",nm)
            break
          }
        }
        setProgress(1)
      })
      analysis_rv(list(fits=fits,fit=ft,comparison=cmp,stages=stages,settings=settings,snapshot=r,reason=reason))
      status_rv(reason)
      showNotification("Estimasi selesai. Periksa status model.",type="message")
    },error=function(e) {
      status_rv(conditionMessage(e))
      showNotification(conditionMessage(e),type="error",duration=15)
    })
  })
  result <- reactive({req(analysis_rv());analysis_rv()})
  fit_data <- reactive(main_fit_table(result()$fit))
  comparison <- reactive(result()$comparison)
  model_status <- reactive(status_table(result()))
  recommendation <- reactive(recommend_norm(analysis_rv()))
  output$analysis_status <- renderText(status_rv())
  output$vb_models <- renderValueBox(valueBox(length(result()$stages),"Model Direncanakan",icon=icon("list"),color="blue"))
  output$vb_converged <- renderValueBox(valueBox(sum(model_status()$Admissible,na.rm=TRUE),"Model Layak",icon=icon("check"),color="green"))
  output$vb_cfi <- renderValueBox({d<-fit_data();valueBox(if(nrow(d)) sprintf("%.3f",d$CFI[1]) else "-", "CFI Configural",icon=icon("chart-line"),color="aqua")})
  output$vb_last <- renderValueBox(valueBox(ifelse(is.na(recommendation()$model),"-",recommendation()$model),"Tahap Didukung",icon=icon("flag"),color="purple"))
  stage_data <- reactive(data.frame(Model=names(result()$stages),Constraints=vapply(result()$stages,function(x) paste(x,collapse=", "),character(1))))
  output$stage_table <- renderDT(make_dt(stage_data()))
  output$fit_table <- renderDT(make_dt(fit_data()))
  output$full_fit <- renderDT(make_dt(result()$fit))
  output$comparison_table <- renderDT({
    d <- comparison()
    validate(need(nrow(d)>0,"Belum ada perbandingan model."))
    make_dt(d,4)%>%DT::formatStyle("Decision",backgroundColor=DT::styleEqual(c("Memenuhi","Tidak memenuhi","Tidak dapat dievaluasi"),c("#D5F5E3","#FADBD8","#FCF3CF")))
  })
  output$lrt_table <- renderDT({
    d <- comparison()
    validate(need(nrow(d)>0,"Belum ada perbandingan model."))
    make_dt(d[,c("Previous_Model","Current_Model","Delta_ChiSquare","Delta_DF","P_Value","LRT_Message")],4)
  })
  output$status_table <- renderDT(make_dt(model_status()))
  # ==========================================================
  # 16. SERVER: RANGKUMAN HASIL
  # ==========================================================
  output$summary_fit <- renderTable(fit_data(),digits=3,striped=TRUE,bordered=TRUE)
  output$summary_comparison <- renderTable({
    d <- comparison()
    if(!nrow(d)) return(data.frame(Status="Belum ada perbandingan model."))
    d[,c("Previous_Model","Current_Model","Delta_CFI","Delta_RMSEA","Delta_SRMR","Delta_ChiSquare","Delta_DF","P_Value","Decision")]
  },digits=4,striped=TRUE,bordered=TRUE)
  output$summary_status <- renderTable(model_status()[,c("Model","Estimated","Converged","Admissible","Error")],striped=TRUE,bordered=TRUE)
  output$decision <- renderUI({
    req(analysis_rv())
    r <- recommendation()
    tagList(h4(paste("Tahap didukung:",ifelse(is.na(r$model),"Belum didukung",r$model))),p(r$reason),p(result()$reason),helpText("Cutoff delta fit merupakan pedoman, bukan bukti kesetaraan mutlak."))
  })
  # ==========================================================
  # 17. SERVER: PLOT FIT DAN DELTA FIT
  # ==========================================================
  output$fit_plot <- renderPlot({
    d <- fit_data()
    validate(need(nrow(d)>0,"Model belum tersedia."))
    d$Model <- factor(d$Model,levels=d$Model)
    p <- d%>%select(Model,CFI,TLI,RMSEA,SRMR)%>%pivot_longer(-Model,names_to="Index",values_to="Value")
    cutoff <- data.frame(Index=c("CFI","TLI","RMSEA","SRMR"),Cutoff=c(.95,.95,.06,.08))
    ggplot(p,aes(Model,Value,group=Index,color=Index))+geom_line(linewidth=1.2)+geom_point(size=3)+geom_hline(data=cutoff,aes(yintercept=Cutoff),color="red",linetype="dashed")+facet_wrap(~Index,scales="free_y",ncol=2)+labs(title="Fit Indices Antar Model",x=NULL)+theme_mi()+theme(axis.text.x=element_text(angle=45,hjust=1),legend.position="none")
  })
  output$delta_plot <- renderPlot({
    d <- comparison()
    validate(need(nrow(d)>0,"Belum ada perbandingan."))
    s <- result()$settings
    p <- bind_rows(
      data.frame(Model=d$Current_Model,Index="Delta CFI",Value=d$Delta_CFI,Cutoff=-s$cfi),
      data.frame(Model=d$Current_Model,Index="Delta RMSEA",Value=d$Delta_RMSEA,Cutoff=s$rmsea),
      data.frame(Model=d$Current_Model,Index="Delta SRMR",Value=d$Delta_SRMR,Cutoff=d$SRMR_Cutoff)
    )
    p$Model <- factor(p$Model,levels=d$Current_Model)
    ggplot(p,aes(Model,Value,fill=Index))+geom_col(width=.65)+geom_point(aes(y=Cutoff),shape=95,size=12,color="red")+geom_hline(yintercept=0)+facet_wrap(~Index,scales="free_y",ncol=1)+labs(title="Delta Fit",x=NULL)+theme_mi()+theme(axis.text.x=element_text(angle=30,hjust=1),legend.position="none")
  })
  # ==========================================================
  # 18. SERVER: DIAGNOSIS PARAMETER
  # ==========================================================
  output$diagnostic_model_ui <- renderUI({
    f <- result()$fits
    available <- names(f)[vapply(f,function(x) x$converged&&x$admissible,logical(1))]
    validate(need(length(available)>0,"Belum ada model layak."))
    selectInput("diagnostic_model","Pilih Model",available)
  })
  selected_model <- reactive({
    validate(need(!is.null(analysis_rv()),"Jalankan analisis terlebih dahulu."))
    fits <- analysis_rv()$fits
    available <- names(fits)[vapply(fits,function(x) !is.null(x$fit)&&isTRUE(x$converged)&&isTRUE(x$admissible),logical(1))]
    validate(need(length(available)>0,"Belum tersedia model CFA yang layak."))
    nm <- input$diagnostic_model
    if(is.null(nm)||!nm%in%available) nm <- available[1]
    fits[[nm]]
  })
  selected_fit <- reactive(selected_model()$fit)
  params <- reactive(get_parameters(selected_fit()))
  factors <- reactive(unique(active_mapping()$Factor))
  loading_data <- reactive(params()%>%filter(op=="=~")%>%transmute(Group,Factor=lhs,Item=rhs,Loading=est,SE=se,Z=z,P_Value=pvalue,Std_Loading=std.all))
  threshold_data <- reactive(params()%>%filter(op=="|")%>%transmute(Group,Item=lhs,Threshold=rhs,Estimate=est,SE=se,Z=z,P_Value=pvalue))
  output$loading_table <- renderDT(make_dt(loading_data()))
  output$threshold_table <- renderDT(make_dt(threshold_data()))
  output$loading_plot <- renderPlot({
    ggplot(loading_data(),aes(Item,Std_Loading,fill=Group))+geom_col(position="dodge")+geom_hline(yintercept=.4,color="red",linetype="dashed")+facet_wrap(~Factor,scales="free_x",ncol=1)+labs(title="Standardized Factor Loading",y="Factor Loading")+theme_mi()
  })
  output$threshold_plot <- renderPlot({
    ggplot(threshold_data(),aes(Item,Estimate,color=Group))+geom_point(position=position_dodge(.4),size=3)+facet_wrap(~Threshold,ncol=1)+labs(title="Threshold Antar Kelompok",y="Threshold")+theme_mi()
  })
  output$intercept_table <- renderDT(make_dt(params()%>%filter(op=="~1",!lhs%in%factors())%>%select(Group,Item=lhs,Estimate=est,SE=se,P_Value=pvalue)))
  output$residual_table <- renderDT(make_dt(params()%>%filter(op=="~~",lhs==rhs,!lhs%in%factors())%>%select(Group,Item=lhs,Variance=est,SE=se,Standardized=std.all)))
  output$latent_mean <- renderDT(make_dt(params()%>%filter(op=="~1",lhs%in%factors())%>%select(Group,Factor=lhs,Mean=est,SE=se,P_Value=pvalue)))
  output$latent_variance <- renderDT(make_dt(params()%>%filter(op=="~~",lhs%in%factors(),rhs%in%factors())%>%select(Group,Factor1=lhs,Factor2=rhs,Estimate=est,SE=se,P_Value=pvalue,Standardized=std.all)))
  output$factor_cor <- renderDT({
    m <- lavInspect(selected_fit(),"cor.lv")
    if(is.matrix(m)) m <- list(Group1=m)
    make_dt(bind_rows(lapply(seq_along(m),function(i) data.frame(Group=names(m)[i],Factor=rownames(m[[i]]),m[[i]],check.names=FALSE))))
  })
  output$reliability <- renderDT({
    tryCatch(make_dt(as.data.frame(semTools::compRelSEM(selected_fit(),tau.eq=FALSE,ord.scale=TRUE,return.df=TRUE))),error=function(e) make_dt(data.frame(Message=conditionMessage(e))))
  })
  output$mi <- renderDT({
    tryCatch(make_dt(lavaan::modindices(selected_fit(),sort.=TRUE)),error=function(e) make_dt(data.frame(Message=conditionMessage(e))))
  })
  output$score_test <- renderDT({
    tryCatch({
      d <- lavaan::lavTestScore(selected_fit(),univariate=TRUE)$uni
      if(is.null(d)) d <- data.frame(Message="Tidak ada kendala kesetaraan yang dapat diuji.")
      make_dt(d)
    },error=function(e) make_dt(data.frame(Message=conditionMessage(e))))
  })
  output$parameters <- renderDT(make_dt(params()))
  output$fitted_syntax <- renderText(selected_model()$syntax)
  output$lavaan_output <- renderPrint({fit <- selected_fit(); summary(fit,fit.measures=TRUE,standardized=TRUE,rsquare=TRUE)})
  # ==========================================================
  # 19. SERVER: PENGATURAN NORMA
  # ==========================================================
  output$norm_factor_ui <- renderUI(selectInput("norm_factor","Skor yang Dinormakan",c("Total",unique(active_mapping()$Factor))))
  outputOptions(output,"norm_factor_ui",suspendWhenHidden=FALSE)
  output$norm_group_ui <- renderUI(selectInput("norm_group","Kelompok Ditampilkan",c("Semua"="__ALL__",levels(active_data()$group))))
  norm_type <- reactive(if(input$norm_type=="automatic") recommendation()$type else input$norm_type)
  norm_mu <- reactive(if(is.null(input$norm_mu)) 100 else input$norm_mu)
  norm_sigma <- reactive(if(is.null(input$norm_sigma)) 15 else input$norm_sigma)
  norm_items <- reactive({
    req(input$norm_factor)
    m <- active_mapping()
    if(input$norm_factor=="Total") m$Item else m$Item[m$Factor==input$norm_factor]
  })
  max_score <- reactive(length(norm_items())*(data_rv()$ncat-1))
  # ==========================================================
  # 20. SERVER: FACTOR SCORE CFA
  # ==========================================================
  factor_scores <- reactive({
    d <- active_data()
    theta <- rep(NA_real_,nrow(d))
    req(input$norm_factor)
    f <- input$norm_factor
    if(f=="Total"&&length(factors())>1) return(theta)
    if(f=="Total") f <- factors()[1]
    if(is.null(analysis_rv())) return(theta)
    nm <- recommendation()$model
    if(is.na(nm)) return(theta)
    fit <- result()$fits[[nm]]$fit
    tryCatch({
      fs <- lavPredict(fit,type="lv",method="EBM",transform=FALSE)
      idx <- lavInspect(fit,"case.idx")
      if(is.matrix(fs)) fs <- list(fs)
      if(!is.list(idx)) idx <- list(idx)
      for(i in seq_along(fs)) {
        if(!f%in%colnames(fs[[i]])||length(idx[[i]])!=nrow(fs[[i]])) stop("Pemetaan factor score tidak valid.")
        theta[idx[[i]]] <- fs[[i]][,f]
      }
      theta
    },error=function(e) {
      showNotification(paste("Factor score:",conditionMessage(e)),type="warning")
      rep(NA_real_,nrow(d))
    })
  })
  individual <- reactive({
    d <- numeric_data()
    data.frame(ID=seq_len(nrow(d)),Group=as.character(d$group),Raw_Score=rowSums(d[,norm_items(),drop=FALSE]),Theta_CFA=factor_scores())
  })
  output$individual_scores <- renderDT(make_dt(individual()))
  # ==========================================================
  # 21. SERVER: NORMA GABUNGAN DAN NORMA KELOMPOK
  # ==========================================================
  pooled_norm <- reactive({
    d <- individual()
    theta <- if(recommendation()$common) d$Theta_CFA else rep(NA_real_,nrow(d))
    make_norm(d$Raw_Score,max_score(),"Gabungan",theta,input$norm_method,input$norm_scale,norm_mu(),norm_sigma())
  })
  group_norm <- reactive({
    d <- individual()
    bind_rows(lapply(unique(d$Group),function(g) {
      x <- d[d$Group==g,,drop=FALSE]
      make_norm(x$Raw_Score,max_score(),g,x$Theta_CFA,input$norm_method,input$norm_scale,norm_mu(),norm_sigma())
    }))
  })
  active_norm <- reactive({
    d <- if(norm_type()=="pooled") pooled_norm() else group_norm()
    if(norm_type()=="group"&&!is.null(input$norm_group)&&input$norm_group!="__ALL__") d <- d[d$Group==input$norm_group,,drop=FALSE]
    d
  })
  observed <- function(d) if(isTRUE(input$observed_only)) d[d$Frequency>0,,drop=FALSE] else d
  output$norm_table <- renderDT({
    d <- observed(active_norm())
    names(d)[names(d)=="Scaled_Score"] <- paste0("Score_",input$norm_scale)
    make_dt(d,input$norm_digits)
  })
  output$pooled_norm <- renderDT(make_dt(observed(pooled_norm()),input$norm_digits))
  output$group_norm <- renderDT(make_dt(observed(group_norm()),input$norm_digits))
  output$all_scales <- renderDT(make_dt(observed(all_scales(active_norm(),norm_mu(),norm_sigma())),input$norm_digits))
  # ==========================================================
  # 22. SERVER: STATISTIK NORMA DAN VALUE BOX
  # ==========================================================
  norm_stats <- reactive({
    d <- individual()
    g <- d%>%group_by(Group)%>%summarise(N=n(),Mean=mean(Raw_Score),SD=sd(Raw_Score),Median=median(Raw_Score),Min=min(Raw_Score),Max=max(Raw_Score),.groups="drop")
    pooled <- data.frame(Group="Gabungan",N=nrow(d),Mean=mean(d$Raw_Score),SD=sd(d$Raw_Score),Median=median(d$Raw_Score),Min=min(d$Raw_Score),Max=max(d$Raw_Score))
    bind_rows(pooled,g)
  })
  norm_sample <- reactive({
    d <- individual()
    if(norm_type()=="group"&&!is.null(input$norm_group)&&input$norm_group!="__ALL__") d <- d[d$Group==input$norm_group,,drop=FALSE]
    d
  })
  separate <- reactive(norm_type()=="group"&&(is.null(input$norm_group)||input$norm_group=="__ALL__"))
  output$vb_norm_type <- renderValueBox(valueBox(if(norm_type()=="pooled") "Gabungan" else "Kelompok","Jenis Norma",icon=icon("users"),color="blue"))
  output$vb_norm_n <- renderValueBox(valueBox(nrow(norm_sample()),"Jumlah Responden",icon=icon("users"),color="aqua"))
  output$vb_norm_mean <- renderValueBox(valueBox(if(separate()) "Per grup" else sprintf("%.2f",mean(norm_sample()$Raw_Score)),"Mean Acuan",icon=icon("chart-line"),color="green"))
  output$vb_norm_sd <- renderValueBox(valueBox(if(separate()) "Per grup" else sprintf("%.2f",sd(norm_sample()$Raw_Score)),"SD Acuan",icon=icon("chart-bar"),color="purple"))
  output$norm_statistics <- renderTable(norm_stats(),digits=3,striped=TRUE,bordered=TRUE)
  output$norm_recommendation <- renderUI(tagList(h4("Rekomendasi Otomatis"),p(recommendation()$reason)))
  output$norm_decision <- renderUI({
    req(input$norm_factor)
    r <- recommendation()
    tagList(h4(if(norm_type()=="pooled") "Norma Gabungan" else "Norma per Kelompok"),p(paste("Faktor:",input$norm_factor,"| Skor maksimum:",max_score())),p(r$reason),
      if(norm_type()=="pooled"&&!r$common) p("Norma gabungan hanya bersifat deskriptif; metrik laten bersama belum didukung."),
      if(input$norm_factor=="Total"&&length(factors())>1) p("Theta tidak dihitung untuk skor total multidimensi. Pilih faktor tertentu."),
      if(!r$common) p("Theta kelompok tidak boleh langsung dianggap berada pada metrik yang ekuivalen.")
    )
  })
  diagnosis_norm <- reactive({
    if(is.null(analysis_rv())||!nrow(comparison())) return(data.frame(Status="Belum ada hasil invariansi."))
    d <- comparison()
    labels <- c(Threshold="Threshold kategori",Metric="Factor Loading",Scalar="Intercept respons laten",Scalar_Joint="Threshold, Loading, Intercept",Strict="Residual Variance",Factor_Variance_Covariance="Latent Variance-Covariance",Factor_Mean="Latent Mean")
    data.frame(Model=d$Current_Model,Parameter=unname(labels[d$Current_Model]),Delta_CFI=d$Delta_CFI,Delta_RMSEA=d$Delta_RMSEA,Delta_SRMR=d$Delta_SRMR,Decision=d$Decision)
  })
  output$norm_diagnosis <- renderTable(diagnosis_norm(),digits=4,striped=TRUE,bordered=TRUE)
  # ==========================================================
  # 23. SERVER: PLOT NORMA
  # ==========================================================
  output$norm_distribution <- renderPlot({
    ggplot(active_norm(),aes(Raw_Score,Percent_Respondents,fill=Group))+geom_col(width=.85)+facet_wrap(~Group,ncol=1)+labs(title="Distribusi Skor Empiris",x="Skor Mentah",y="Persentase Responden")+theme_mi()
  })
  output$norm_cumulative <- renderPlot({
    ggplot(active_norm(),aes(Raw_Score,Cumulative_Percent,color=Group))+geom_step(linewidth=1.2)+geom_hline(yintercept=c(25,50,75),linetype="dashed",color="gray50")+labs(title="Distribusi Kumulatif",x="Skor Mentah",y="Persentase Kumulatif")+theme_mi()
  })
  score_plot <- function(d,title) {
    p <- ggplot(d,aes(Raw_Score,Scaled_Score,color=Group))
    p <- if(input$norm_scale%in%c("Stanine","Sten","Percentile")) p+geom_step(linewidth=1.2) else p+geom_line(linewidth=1.2)
    p+labs(title=title,x="Skor Mentah",y=input$norm_scale)+theme_mi()
  }
  output$norm_conversion <- renderPlot(score_plot(active_norm(),"Konversi Skor"))
  output$norm_comparison <- renderPlot(score_plot(bind_rows(pooled_norm(),group_norm()),"Perbandingan Norma Antar Kelompok"))
  output$theta_plot <- renderPlot({
    d <- active_norm()%>%filter(is.finite(Theta_CFA))
    validate(need(nrow(d)>0,"Pilih faktor tertentu dan jalankan analisis CFA terlebih dahulu."))
    ggplot(d,aes(Raw_Score,Theta_CFA,color=Group))+geom_line()+geom_point(aes(size=N_Theta))+geom_hline(yintercept=0,linetype="dashed")+labs(title="Skor Mentah ke Theta CFA",subtitle="Rerata EBM pada skor mentah teramati",x="Skor Mentah",y=expression(theta))+theme_mi()
  })
  # ==========================================================
  # 24. SERVER: PERBEDAAN THRESHOLD DAN FACTOR LOADING
  # ==========================================================
  configural_parameters <- reactive({
    x <- result()$fits$Configural
    validate(need(!is.null(x)&&x$converged&&x$admissible,"Configural belum layak."))
    get_parameters(x$fit)
  })
  parameter_difference <- function(d) {
    groups <- unique(d$Group)
    wide <- d%>%pivot_wider(names_from=Group,values_from=Estimate)
    if(length(groups)>1) for(g in groups[-1]) wide[[paste0("Delta_",g)]] <- wide[[g]]-wide[[groups[1]]]
    wide
  }
  threshold_diff <- reactive(parameter_difference(configural_parameters()%>%filter(op=="|")%>%transmute(Item=lhs,Threshold=rhs,Group,Estimate=est)))
  loading_diff <- reactive(parameter_difference(configural_parameters()%>%filter(op=="=~")%>%transmute(Factor=lhs,Item=rhs,Group,Estimate=std.all)))
  output$threshold_difference <- renderDT(make_dt(threshold_diff()))
  output$loading_difference <- renderDT(make_dt(loading_diff()))
  # ==========================================================
  # 25. SERVER: LAPORAN SEMUA TABEL
  # ==========================================================
  report_tables <- reactive({
    r <- result()
    tables <- list("Fit Indices"=fit_data(),"Perbandingan Model"=comparison(),"Status Estimasi"=model_status(),"Pemetaan Butir"=r$snapshot$mapping,"Statistik Kelompok"=group_stats())
    rec <- recommendation()
    tables[["Rekomendasi Norma"]] <- data.frame(Jenis_Norma=rec$type,Model=rec$model,Dasar=rec$reason)
    for(nm in names(r$fits)) {
      x <- r$fits[[nm]]
      if(x$converged&&x$admissible) {
        p <- get_parameters(x$fit)
        tables[[paste("Factor Loading",nm)]] <- p%>%filter(op=="=~")%>%select(Group,Factor=lhs,Item=rhs,Loading=est,SE=se,Std_Loading=std.all)
        tables[[paste("Threshold",nm)]] <- p%>%filter(op=="|")%>%select(Group,Item=lhs,Threshold=rhs,Estimate=est,SE=se)
      }
    }
    # Norma seluruh faktor dan skor total
    d <- numeric_data()
    m <- active_mapping()
    domains <- c("Total",unique(m$Factor))
    for(f in domains) {
      it <- if(f=="Total") m$Item else m$Item[m$Factor==f]
      scores <- rowSums(d[,it,drop=FALSE])
      mx <- length(it)*(data_rv()$ncat-1)
      pooled <- make_norm(scores,mx,"Gabungan",method=input$norm_method,scale=input$norm_scale,mu=norm_mu(),sigma=norm_sigma())
      separate_norm <- bind_rows(lapply(levels(d$group),function(g) make_norm(scores[d$group==g],mx,g,method=input$norm_method,scale=input$norm_scale,mu=norm_mu(),sigma=norm_sigma())))
      tables[[paste("Norma Gabungan",f)]] <- all_scales(pooled,norm_mu(),norm_sigma())
      tables[[paste("Norma Kelompok",f)]] <- all_scales(separate_norm,norm_mu(),norm_sigma())
    }
    if(!is.null(input$norm_factor)&&input$norm_factor%in%domains) tables[["Norma Aktif dan Theta CFA"]] <- all_scales(active_norm(),norm_mu(),norm_sigma())
    tables <- tables[vapply(tables,function(x) nrow(x)>0,logical(1))]
    lapply(tables,round_data,digits=3)
  })
  # ==========================================================
  # 26. SERVER: MARKDOWN DAN HTML
  # ==========================================================
  markdown_table <- function(d) {
    clean <- function(x) gsub("|","&#124;",gsub("[\\r\\n]+"," ",as.character(x)),fixed=TRUE)
    row <- function(x) paste0("| ",paste(clean(x),collapse=" | ")," |")
    c(row(names(d)),row(rep("---",ncol(d))),vapply(seq_len(nrow(d)),function(i) row(unlist(d[i,,drop=FALSE],use.names=FALSE)),character(1)))
  }
  report_text <- reactive({
    r <- result()
    rec <- recommendation()
    txt <- c("# Measurement Invariance Test","",paste("**Tanggal:**",Sys.Date()),"","**Estimator:** WLSMV","","**Identifikasi:** Wu & Estabrook (2016)","",paste("**N:**",nrow(r$snapshot$prepared)),"","## Model CFA","","```",r$snapshot$model,"```","",paste("**Kesimpulan:**",rec$reason),"")
    tables <- report_tables()
    for(nm in names(tables)) txt <- c(txt,paste("##",nm),"",markdown_table(tables[[nm]]),"")
    txt <- c(txt,"## Catatan Metodologis","","- Norma berdasarkan distribusi empiris sampel.","- Theta CFA menggunakan model probit, bukan logit Rasch.","- Norma per kelompok tidak otomatis menyetarakan metrik antarkelompok.","- Perbedaan parameter configural bersifat diagnostik, bukan bukti DIF.","- IQ hanya merupakan metrik skor standar.")
    paste(txt,collapse="\n")
  })
  output$report_text <- renderText(report_text())
  report_html <- reactive({
    validate(need(!is.null(analysis_rv()),"Jalankan analisis terlebih dahulu."))
    tables <- report_tables()
    sections <- lapply(names(tables),function(nm) {
      d <- tables[[nm]]
      head <- tags$thead(tags$tr(lapply(names(d),tags$th)))
      body <- tags$tbody(lapply(seq_len(nrow(d)),function(i) tags$tr(lapply(d[i,,drop=FALSE],function(x) tags$td(as.character(x))))))
      tagList(h3(nm),tags$table(head,body),hr())
    })
    div(class="report",h1("Measurement Invariance Test"),p(paste("Tanggal:",Sys.Date())),p("Estimator: WLSMV"),p(recommendation()$reason),pre(result()$snapshot$model),tagList(sections))
  })
  output$report_preview <- renderUI(report_html())
  output$download_md <- downloadHandler(filename=function() paste0("Invariance_",Sys.Date(),".md"),content=function(file) writeLines(enc2utf8(report_text()),file,useBytes=TRUE))
  output$download_html <- downloadHandler(filename=function() paste0("Invariance_",Sys.Date(),".html"),content=function(file) htmltools::save_html(tagList(tags$head(tags$meta(charset="UTF-8"),tags$style("body{font-family:Arial;margin:30px}table{border-collapse:collapse;width:100%}td,th{padding:6px;border-bottom:1px solid #ddd}th{background:#eaf2f8}")),report_html()),file=file))
  # ==========================================================
  # 27. SERVER: WORD REPORT - OFFICER TANPA FLEXTABLE
  # ==========================================================
  output$download_word <- downloadHandler(
    filename=function() paste0("Invariance_",Sys.Date(),".docx"),
    content=function(file) {
      doc <- officer::read_docx()
      section <- officer::prop_section(page_size=officer::page_size(orient="landscape"),page_margins=officer::page_mar(top=.6,bottom=.6,left=.6,right=.6))
      doc <- officer::body_set_default_section(doc,section)
      doc <- officer::body_add_par(doc,"MEASUREMENT INVARIANCE TEST",style="heading 1")
      doc <- officer::body_add_par(doc,paste("Tanggal:",Sys.Date()))
      doc <- officer::body_add_par(doc,"Estimator WLSMV - Wu & Estabrook (2016)")
      doc <- officer::body_add_par(doc,recommendation()$reason)
      doc <- officer::body_add_par(doc,result()$snapshot$model)
      tables <- report_tables()
      for(nm in names(tables)) {
        d <- tables[[nm]]
        doc <- officer::body_add_par(doc,nm,style="heading 2")
        if(ncol(d)<=8) {
          doc <- officer::body_add_table(doc,value=d,header=TRUE)
        } else {
          keys <- intersect(c("Group","Raw_Score","Model","Item","Previous_Model","Current_Model"),names(d))
          if(!length(keys)) keys <- names(d)[1]
          other <- setdiff(names(d),keys)
          panels <- split(other,ceiling(seq_along(other)/max(1,8-length(keys))))
          for(j in seq_along(panels)) {
            doc <- officer::body_add_par(doc,paste("Panel",j))
            doc <- officer::body_add_table(doc,value=d[,c(keys,panels[[j]]),drop=FALSE],header=TRUE)
          }
        }
        doc <- officer::body_add_par(doc,"")
      }
      doc <- officer::body_add_par(doc,"Catatan: Norma bersifat empiris; theta CFA bukan logit Rasch/PCM.")
      print(doc,target=file)
    }
  )
}
# ============================================================
# 28. RUN APPLICATION
# ============================================================
shinyApp(ui=ui,server=server)
