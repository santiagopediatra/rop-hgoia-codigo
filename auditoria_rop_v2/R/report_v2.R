doc <- read_docx()
navy <- "#14354B"
page <- function(title,first=FALSE){
 if(!first) doc <<- body_add_break(doc)
 doc <<- body_add_fpar(doc,fpar(ftext("ROP    /    SCREENING COVERAGE                                     15 DEC 2026",
        fp_text(font.size=9,bold=TRUE,color="#087477"))))
 doc <<- body_add_par(doc,title,style="heading 1")
}
note <- function(x) doc <<- body_add_fpar(doc,fpar(ftext(x,fp_text(font.size=9,color=navy))))
tab <- function(d,w,heads=names(d),sz=9) {
 for (j in seq_along(d)) if(is.numeric(d[[j]])) d[[j]] <- format(round(d[[j]],3),trim=TRUE,scientific=FALSE,decimal.mark=".")
 names(d) <- heads
 ft <- flextable(d) |> theme_booktabs() |> fontsize(size=sz,part="all") |>
   bg(i=seq(1,nrow(d),by=2),bg="#EDF4F6",part="body") |>
   bg(bg=navy,part="header") |> color(color="white",part="header") |>
   bold(part="header") |> padding(padding=3,part="all") |>
   align(j=2:ncol(d),align="center",part="all") |> width(width=w/sum(w)*6.15)
 doc <<- body_add_flextable(doc,ft)
}
page("Cohort and screening coverage",TRUE)
note("The validated cohort contained 693 examinations of 536 infants. Of the 463 eligible infants, 48 had documented ROP, including 16 with severe ROP. Treatment was recorded for 31 infants.")
tab(cov,c(1.8,1,1.4,1.4),c("Criterion","Eligible","Severe ROP","Treated"))
note("Among 415 infants without documented ROP, 278 had a verified final examination and 137 did not.")
doc <- body_add_par(doc,"Birth weight corrections",style="heading 2")
tab(read.csv(dest("Weight_audit.csv")) |> filter(file=="ROP_neonatos_analitica.rds") |> select(id_rn,before,after),c(1,1,1),c("Infant","Before (g)","After (g)"))
note("The investigator verified both weights in the medical records. The four corrected datasets differ from the frozen files only in the weight field for these two infants.")
doc <- body_add_par(doc,"Table 2. Birth weight by ROP status",style="heading 2")
tab(t2w,c(.8,1.6,1.6,1.6,.55),c("Version","No documented ROP","Non-severe ROP","Severe ROP","SMD"),8)
note("Values are medians (interquartile ranges) in grams. The standardized mean difference (SMD) compares all infants with ROP with those without documented ROP.")
page("Table 2. Infant and maternal characteristics")
tab(t2,c(2.1,1.3,1.3,1.3,.55),c("Characteristic","No documented ROP (415)","Non-severe ROP (32)","Severe ROP (16)","SMD"),8)
note("Values are medians (interquartile ranges) or n/N (%). Denominators exclude missing observations. Oxygen days refer to the recorded period up to diagnosis or the first examination.")
page("Table 3. Outcomes by stratum")
both <- pre
for(j in 2:5) both[[j]] <- ifelse(pre[[j]]==post[[j]],pre[[j]],paste(pre[[j]],post[[j]],sep=" → "))
tab(both,c(2,1,1,1,1),c("Stratum","Infants","Any ROP","Severe ROP","Treated"))
note("Counts are shown before → after correction. A single count indicates no change. GA denotes gestational age in completed weeks and BW denotes birth weight in grams.")
doc <- body_add_par(doc,"B2. Follow-up by gestational age",style="heading 2")
tab(b2,c(.75,.5,1.2,1.4,1.6),c("GA","N","Visits","Maximum PMA","Unverified, n/N (%)"))
note("Visits and maximum postmenstrual age (PMA) in weeks are medians (interquartile ranges). The last column includes only infants without documented ROP. Overall, 137/415 (33.0%) lacked a verified final examination.")
page("Table S8. Treated infants without severe ROP")
s8$GA <- round(s8$GA,2)
tab(s8,c(.5,.48,.5,.46,.58,.58,.65,.65,1.6),c("Case","Zone","Stage","Plus","A-ROP","GA","Before","After","Treatment"),8)
note("GA is expressed in decimal weeks, and both weight columns are in grams. A-ROP denotes aggressive ROP. The selected eye had the highest stage, then the lowest zone, then plus disease, followed by consultation order.")
doc <- body_add_par(doc,"B1. Final examination",style="heading 2")
tab(b1,c(1,.6,.9,.6,.6,.6,.6,.9,.65),c("Verified","N","Median","P25","P75","Min","Max","<37 wk","%"),8)
note("PMA in weeks at the last recorded examination among infants without documented ROP.")
page("Data completeness")
tab(st,c(2.5,1,1,1,1),c("Table 2 variable","Available","Missing","Available %","Missing %"),8.5)
note("STROBE 12(c). All percentages use 463 eligible infants as the denominator.")
page("Birth weight review")
note("Fenton 2013, SimKid fent0. Birth weight below the lower sex-specific third percentile or above the higher sex-specific 97th percentile for completed gestational age.")
flags$eg <- round(flags$eg,2)
tab(flags,c(1,1,1),c("Infant ID","GA (weeks)","Birth weight (g)"),8)
page("Tables S3 and S4. Infants born at ≥32 weeks")
tab(s3,c(.7,1,1,1.5),c("Case","GA (weeks)","Weight (g)","SGA category"))
note("Table S3 includes 12 infants with documented ROP. Classification uses completed weeks of gestation.")
tab(s4,c(1,.65,1.2,1.3,1),c("Documented ROP","N","Definite SGA","Indeterminate","Not SGA"))
note("Definite small for gestational age (SGA) indicates weight below the female 10th percentile. Not SGA indicates weight at or above the male 10th percentile. The remaining weights are indeterminate.")
for(i in 1:2){
 page(c("Figure 1. Cohort selection","Figure 2. Gestational age and birth weight")[i])
 doc <- body_add_img(doc,dest(paste0("Figure_",i,".png")),width=6.1,height=6.1*125/180)
 note("ROP = retinopathy of prematurity.")
}
print(doc,target=dest("ROP_review.docx"))
