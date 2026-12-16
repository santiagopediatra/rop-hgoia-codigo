source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
dir.create(dest(),recursive=TRUE,showWarnings=FALSE,mode="0700")
m <- read.table(frozen("originales.md5"),colClasses="character")
stopifnot(nrow(m)==4,all(tools::md5sum(frozen(m$V2))==m$V1))
r <- read.csv(frozen("correcciones_post.csv"))
stopifnot(nrow(r)==2L, "eg_verificada" %in% names(r), all(is.finite(r$eg_verificada)), !anyNA(r$id_rn), !anyDuplicated(r$id_rn), all(r$variable=="peso"),
          all(is.finite(r$valor_anterior)), all(is.finite(r$valor_nuevo)),
          all(r$valor_nuevo != r$valor_anterior), all(r$valor_nuevo >=400 & r$valor_nuevo<=4500))
auditar <- function(x,y) {
  j <- which(x$id_rn %in% r$id_rn)
  k <- match(x$id_rn[j],r$id_rn)
  stopifnot(setequal(k,1:2),all(x$peso[j]==r$valor_anterior[k]),
            all(y$peso[j]==r$valor_nuevo[k]),all(x$eg[j]==r$eg_verificada[k]))
  y$peso[j] <- x$peso[j]
  stopifnot(identical(x,y))
}
diffs <- lapply(m$V2,function(f){
  x <- readRDS(frozen(f))
  y <- x
  j <- which(x$id_rn %in% r$id_rn)
  k <- match(x$id_rn[j],r$id_rn)
  stopifnot(all(x$peso[j]==r$valor_anterior[k]))
  y$peso[j] <- r$valor_nuevo[k]
  auditar(x,y)
  path <- frozen(sub("[.]rds$","_v20261215.rds",f))
  if(!file.exists(path)) saveRDS(y,path)
  auditar(x,readRDS(path))
  data.frame(file=f,id_rn=x$id_rn[j],record=if("id_consulta"%in%names(x))x$id_consulta[j] else x$id_rn[j],
             variable="peso",before=x$peso[j],after=y$peso[j])
})
write.csv(do.call(rbind,diffs),dest("Weight_audit.csv"),row.names=FALSE)
b <- leer_v2("ROP_neonatos_analitica")
q <- leer_v2("ROP_consultas_maestra")
n <- subset(b,pob_criterios)
stopifnot(!anyDuplicated(b$id_rn),setequal(b$id_rn,q$id_rn),!anyDuplicated(q$id_consulta))
criteria <- with(n,list(eg<32,eg<33,eg<33|peso<1500))
counts <- function(y) vapply(criteria,function(z)sum(z & y),integer(1))
ok <- function(x) !is.na(x)&grepl("NORMAL|MADUR",x,ignore.case=TRUE)&!grepl("INMADUR|IMMADUR",x,ignore.case=TRUE)
last <- q |> dplyr::filter(!is.na(egc_num)) |> dplyr::group_by(id_rn) |>
 dplyr::slice_max(egc_num,with_ties=TRUE) |> dplyr::summarise(v=all(ok(rop_od_texto)&ok(rop_oi_texto)))
v <- n$id_rn %in% last$id_rn[last$v]
no <- n$rop_cualquier_ojo==0
actual <- c(nrow(q),nrow(b),nrow(n),sum(!no),sum(n$rop_tipo1),sum(n$tratamiento_registrado),
            counts(TRUE),counts(n$rop_tipo1),counts(n$tratamiento_registrado),sum(no&v),sum(no&!v),
            sum(!no&!n$rop_tipo1),sum(no))
expected <- c(693,536,463,48,16,31,250,329,369,13,15,16,22,24,28,278,137,32,415)
checks <- data.frame(metric=c("Visits","Infants","Eligible","Any ROP","Severe ROP","Treated",
  unlist(lapply(c("Eligible","Severe ROP","Treated"),paste,c("HGOIA","Colombia","Argentina"))),
  "Verified","Unverified","Non-severe ROP","No documented ROP"),expected,actual)
print(checks)
stopifnot(all(actual==expected))
write.csv(checks,dest("Controls.csv"),row.names=FALSE)
