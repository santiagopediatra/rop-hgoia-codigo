source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
library(dplyr)
library(ggplot2)
library(grid)
library(officer)
library(flextable)
b <- leer_v2("ROP_neonatos_analitica")
q <- leer_v2("ROP_consultas_maestra")
p <- filter(b,pob_criterios)
old <- filter(readRDS(frozen("ROP_neonatos_analitica.rds")),pob_criterios)
stopifnot(identical(old$id_rn,p$id_rn))
readtab <- function(x) read.csv(dest("intermedias",paste0(x,".csv")),check.names=FALSE)
save <- function(x,name) write.csv(x,dest(paste0(name,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
groups <- with(p,ifelse(rop_tipo1,3L,rop_cualquier_ojo+1L))
stopifnot(nrow(q)==693,nrow(b)==536,nrow(p)==463,all(tabulate(groups,3)==c(415,32,16)))
load(frozen("SimKid_fent0.rda"))
bounds <- fent0 |> filter(VAR=="WTKG",CHART=="FENTON") |>
  mutate(week=as.integer(sub(".*\\[([0-9]+),.*","\\1",AGEGRP))) |>
  group_by(week) |> summarise(low=round(1000*min(P3),6),high=round(1000*max(P97),6),sexes=n_distinct(SEXF))
z <- p |> mutate(week=floor(eg)) |> left_join(bounds,by="week")
stopifnot(all(z$sexes==2),all(is.finite(z$low)),all(is.finite(z$high)))
flags <- z |> filter(peso<low|peso>high) |> select(id_rn,eg,peso) |> arrange(eg,peso)
save(flags,"Fenton_review")
vars <- c("eg","peso","apgar_5","edad_materna","cesarea_limpia","preeclampsia_limpia",
 "rpm_6h_limpia","resp_limpia","apnea_limpia","sepsis_limpia","ecn_limpia","pca_limpia",
 "hiv_limpia","transfusion_limpia","dias_oxigeno_max","dias_hospitalizacion_max")
labels <- c("Gestational age (weeks)","Birth weight (g)","5-minute Apgar score","Maternal age (years)",
 "Cesarean delivery","Preeclampsia","Membrane rupture (6 h)","Respiratory disease","Apnea","Sepsis",
 "Necrotizing enterocolitis","Patent ductus arteriosus","Intraventricular hemorrhage","Transfusion",
 "Oxygen therapy (days)","Hospital stay (days)")
miss <- colSums(is.na(p[,vars]))
st <- data.frame(Variable=labels,Available=463-miss,Missing=miss,Available_pct=round(100*(463-miss)/463,1),
                 Missing_pct=round(100*miss/463,1))
save(st,"STROBE_12c")
t2 <- readtab("T1_caracteristicas")
names(t2) <- c("Variable","No documented ROP","Non-severe ROP","Severe ROP","SMD")
t2$Variable <- labels
save(t2,"Table_2")
weight <- function(x,version) {
  med <- function(y) sprintf("%.1f (%.1f–%.1f)",median(y),quantile(y,.25),quantile(y,.75))
  a <- x[groups>1]; b0 <- x[groups==1]
  data.frame(Version=version,No_ROP=med(b0),Non_severe=med(x[groups==2]),Severe=med(x[groups==3]),
             SMD=round((mean(a)-mean(b0))/sqrt((var(a)+var(b0))/2),3))
}
t2w <- bind_rows(weight(old$peso,"Before"),weight(p$peso,"After"))
stopifnot(all(unlist(t2w[2,-1])==unlist(t2[2,-1])))
save(t2w,"Table_2_weight_comparison")
strata <- function(d) {
  w <- d$peso; e <- d$eg
  sets <- list(e<28,e>=28&e<32,e>=32&e<34,e>=34,w<1000,w>=1000&w<1500,w>=1500&w<2000,w>=2000,
               e<32&w<1500,e<32&w>=1500,e>=32&w<1500,e>=32&w>=1500)
  out <- do.call(rbind,lapply(sets,function(i)c(N=sum(i),Any=sum(groups[i]>1),Severe=sum(groups[i]==3),Treated=sum(d$tratamiento_registrado[i]))))
  data.frame(Stratum=c("GA <28","GA 28–31","GA 32–33","GA 34–36","BW <1000","BW 1000–1499","BW 1500–1999","BW ≥2000",
  "GA <32, BW <1500","GA <32, BW ≥1500","GA ≥32, BW <1500","GA ≥32, BW ≥1500"),out)
}
pre <- strata(old); post <- strata(p)
raw <- readtab("T2_incidencia")
stopifnot(all(raw$N==rep(post$N,each=3)),all(raw$n==as.vector(t(as.matrix(post[,3:5])))))
save(bind_rows(Before=pre,After=post,.id="Version"),"Table_3_comparison")
save(data.frame(Stratum=rep(post$Stratum,each=3),Outcome=rep(c("Any ROP","Severe ROP","Treated"),12),
  n=raw$n,N=raw$N,Percent=raw$porcentaje,Lower_95=raw$IC95_CP_inferior_pct,Upper_95=raw$IC95_CP_superior_pct),"Table_3")
s8 <- readtab("A_casos")
names(s8) <- c("Case","Zone","Stage","Plus","A_ROP","GA","After","Treatment")
s8$Plus <- recode(s8$Plus,"Sí"="Yes","No registrado"="Unrecorded")
s8$Treatment <- gsub("láser","laser",gsub("Láser","Laser",s8$Treatment))
idx <- which(p$tratamiento_registrado & !p$rop_tipo1)
stopifnot(all(s8$After==p$peso[idx]),all(abs(s8$GA-p$eg[idx])<1e-7))
s8 <- mutate(s8,Before=old$peso[idx],.before=After)
save(s8,"Table_S8_comparison")
save(count(s8,Zone,Stage,Plus),"Table_S8_counts")
B <- readtab("B2_estratos")
stopifnot(sum(B$unverified)==137,sum(B$no_rop)==415)
iq <- function(a,l,h) sprintf("%g (%g–%g)",a,l,h)
b2 <- with(B,data.frame(GA=EG,N=n,Visits=iq(Consultas,C25,C75),PMA=iq(EPM,E25,E75),
      Unverified=sprintf("%d/%d (%.1f%%)",unverified,no_rop,100*unverified/no_rop)))
save(b2,"B2")
b1 <- readtab("B1_seguimiento")
names(b1) <- c("Verified","N","Median","P25","P75","Min","Max","Below_37","Percent")
b1$Verified[b1$Verified=="Sí"] <- "Yes"
save(b1,"B1")
s3 <- readtab("C_S3")
names(s3) <- c("Case","GA","BW","SGA")
s3$SGA <- recode(s3$SGA,"PEG cierto"="Definite SGA","No PEG"="Not SGA","Indeterminado"="Indeterminate")
s4 <- readtab("C_S4")
names(s4) <- c("ROP","N","Definite","Indeterminate","Not_SGA")
s4$ROP[s4$ROP=="Sí"] <- "Yes"
save(s3,"Table_S3");save(s4,"Table_S4")
controls <- read.csv(dest("Controls.csv"))
cov <- data.frame(Criterion=c("HGOIA","Colombia","Argentina"),Eligible=controls$actual[7:9],
  Severe=paste0(controls$actual[10:12],"/16"),Treated=paste0(controls$actual[13:15],"/31"))
save(cov,"Coverage")
source(file.path(root,"R","figures_v2.R"),local=TRUE)
source(file.path(root,"R","report_v2.R"),local=TRUE)
# English exports for the supplemental analyses from 04–08.
export <- function(src,out,cols){
 d <- readtab(src)
 stopifnot(ncol(d)==length(cols))
 if("criterio"%in%names(d)) d$criterio <- gsub(" o "," or ",gsub(" s\\)"," weeks)",gsub("OPS","PAHO",d$criterio)))
 if("variable"%in%names(d)) d$variable <- labels
 if("resultado"%in%names(d)) d$resultado <- gsub("IC95%","95% CI",d$resultado,fixed=TRUE)
 for(j in seq_along(d)) if(is.character(d[[j]])) d[[j]][which(d[[j]]=="SI")] <- "YES"
 names(d) <- cols
 save(d,out)
}
export("Tabla3_criterios_LATAM","Screening_criteria",c("Criterion","Eligible","Severe_ROP","Lower_95","Upper_95","Strict_ETROP","Any_ROP","Eligible_per_severe_case","Missed_severe_IDs"))
export("TablaS1_criterios_LATAM","Screening_S1",c("Criterion","Prior","Severe_ROP","Posterior_mean_pct","Lower_95_CrI","Upper_95_CrI","Probability_sensitivity_ge_90_pct"))
export("TablaS2_criterios_LATAM","Screening_S2",c("Criterion","Unverified_inside","Unverified_outside","Indeterminate_outside"))
export("Analisis_restringido_ROP","Restricted_analysis",c("Any_ROP","Verified_no_ROP","ROP_pct","Lower_95","Upper_95"))
export("T4_casos_rop_eg_ge32","Cases_GA_ge32",c("id_rn","GA","BW","Severe_ROP","Treated","PMA_diagnosis","Oxygen_days","Apnea","Sepsis","IVH","Transfusion"))
export("T5_caracteristicas_eg_ge32","Characteristics_GA_ge32",c("Variable","ROP","No_documented_ROP","SMD"))
export("T6_oportunidad_primer_examen","First_examination",c("GA","Delay_weeks_median_IQR","Delay_up_to_1_week","Delay_over_2_weeks","Severe_ROP","Severe_ROP_with_timing","Severe_ROP_at_first_exam"))
export("tabla_sensibilidad_tratados","Treated_coverage",c("Criterion","Included","Treated","Coverage_pct","Lower_95","Upper_95","Result"))
export("tabla_cota_no_verificados","Unverified_bounds",c("Criterion","Outside","Unverified","Verified","Severe","Percent","Upper_95","Expected_cases","Maximum_cases"))
export("C_p10","Fenton_P10",c("Week","Boys_g","Girls_g"))
zip::zipr(dest("ROP_review_files.zip"),list.files(dest(),pattern="[.](csv|docx|png|tiff)$",full.names=TRUE))
