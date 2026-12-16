source(here::here("auditoria_rop_v2","R","frozen.R"),local=TRUE)
library(dplyr)
n <- leer_v2("ROP_neonatos_analitica") |> filter(pob_criterios)
q <- leer_v2("ROP_consultas_maestra") |> semi_join(n, by="id_rn")
control <- function(nombre, valor, esperado) {
  message(nombre, " = ", paste(valor,collapse=", "))
  if(!isTRUE(all.equal(as.numeric(valor),as.numeric(esperado)))) stop(nombre, " no coincide",call.=FALSE)
}
control("N",nrow(n),463)
control("ROP",sum(n$rop_cualquier_ojo),48)
control("Grave",sum(n$rop_tipo1),16)
control("Tratados",sum(n$tratamiento_registrado),31)
ok <- function(x) !is.na(x) & grepl("NORMAL|MADUR",x,ignore.case=TRUE) & !grepl("INMADUR|IMMADUR",x,ignore.case=TRUE)
u <- q |> filter(!is.na(egc_num)) |> group_by(id_rn) |> slice_max(egc_num,with_ties=TRUE) |>
  summarise(epm=max(egc_num),ver=all(ok(rop_od_texto)&ok(rop_oi_texto)))
n <- n |> left_join(u,by="id_rn") |> mutate(ver=coalesce(ver,FALSE))
s <- filter(n,rop_cualquier_ojo==0)
control("Sin verificar",sum(!s$ver),137)
control("Verificados",sum(s$ver),278)
a <- filter(n,tratamiento_registrado,!rop_tipo1)
control("A",nrow(a),15)
out <- dest("intermedias")
dir.create(out,recursive=TRUE,showWarnings=FALSE)
ruta <- function(x) file.path(out,x)
guardar <- function(x,f) {
  print(as.data.frame(x),row.names=FALSE)
  write.csv(x,ruta(paste0(f,".csv")),row.names=FALSE,fileEncoding="UTF-8")
}
ojo <- function(o) {
  d <- q |> semi_join(a,by="id_rn")
  campo <- function(v) d[[paste0(v,"_",o)]]
  tibble(id_rn=d$id_rn,id_consulta=d$id_consulta,rop=campo("rop_presente"),
         estadio=campo("estadio"),zona=campo("zona"),p=campo("plus"),
         ar=campo("agresiva"),texto=d[[paste0("rop_",o,"_texto")]])
}
peor <- bind_rows(ojo("od"),ojo("oi")) |> filter(rop==1) |>
  arrange(desc(estadio),zona,desc(p),id_consulta) |> distinct(id_rn,.keep_all=TRUE)
a <- left_join(a,peor,by="id_rn")
stopifnot(with(a,all(zona==zona_min & estadio==estadio_max & p==plus & ar==agresiva)))
print(unique(a$texto))
A <- a |> transmute(Caso=row_number(), Zona=zona,Estadio=estadio,
  Plus=case_when(p | grepl("CONPLUS",texto)~"Sí",grepl("SIN *PLUS|NO PLUS",texto)~"No",TRUE~"No registrado"),
  A_ROP=ifelse(ar,"Sí","No"),EG=eg,Peso=peso,Modalidad=modalidad)
Frec <- count(A,Zona,Estadio,Plus)
guardar(A,"A_casos")
guardar(Frec,"A_frecuencias")
stopifnot(!anyNA(n$epm),all(n$n_consultas==as.integer(table(q$id_rn)[as.character(n$id_rn)])))
Q <- function(x,p) unname(quantile(x,p,type=7))
B1 <- s |> group_by(Verificado=ifelse(ver,"Sí","No")) |>
  summarise(n=n(),Mediana=median(epm),P25=Q(epm,.25),P75=Q(epm,.75),
            Min=min(epm),Max=max(epm),Menor37=sum(epm<37),Porcentaje=round(100*Menor37/n,1))
guardar(B1,"B1_seguimiento")
B2 <- n |> group_by(EG=cut(eg,c(-Inf,28,32,34,37),right=FALSE,labels=c("<28","28–31","32–33","34–36"))) |>
  summarise(n=n(),Consultas=median(n_consultas),C25=Q(n_consultas,.25),C75=Q(n_consultas,.75),
            EPM=median(epm),E25=Q(epm,.25),E75=Q(epm,.75),unverified=sum(!ver & rop_cualquier_ojo==0),no_rop=sum(rop_cualquier_ojo==0))
control("B2",c(sum(B2$unverified),sum(B2$no_rop)),c(137,415))
control("Estratos",c(sum(B2$n),B2$n[1:2],sum(B2$n[3:4])),c(463,58,192,213))
stopifnot(nrow(B2)==4,!anyNA(B2$EG))
control("Estratos según T2_incidencia.csv",B2$n,c(58,192,139,74))
guardar(B2,"B2_estratos")
g <- filter(n,eg>=32)
control("EG ≥32",nrow(g),213)
control("Casos",sum(g$rop_cualquier_ojo),12)
# https://rdrr.io/cran/SimKid/man/fent0.html
archivo <- frozen("SimKid_fent0.rda")
stopifnot(tools::md5sum(archivo)[[1]]=="3ffe1561f8b426f35ed8c984fe6291b2")
load(archivo)
lim <- fent0 |> filter(CHART=="FENTON",VAR=="WTKG") |>
  transmute(sem=as.integer(sub(".*\\[([0-9]+),.*","\\1",AGEGRP)),sexo=ifelse(SEXF==1,"Niñas","Niños"),p10=round(P10*1000,6)) |>
  filter(sem %in% floor(g$eg)) |> tidyr::pivot_wider(names_from=sexo,values_from=p10)
stopifnot(all(lim$Niñas<lim$Niños),setequal(lim$sem,floor(g$eg)))
guardar(lim,"C_p10")
g <- g |> mutate(sem=floor(eg)) |> left_join(lim,by="sem")
stopifnot(!anyNA(g$peso),!anyNA(g$Niñas))
g <- g |> mutate(PEG=case_when(peso<Niñas~"PEG cierto",peso>=Niños~"No PEG",TRUE~"Indeterminado"))
C <- g |> filter(rop_cualquier_ojo==1) |> transmute(EG=eg,Peso=peso,PEG)
D <- g |> group_by(ROP=ifelse(rop_cualquier_ojo==1,"Sí","No")) |>
  summarise(n=n(),Cierto=sum(PEG=="PEG cierto"),Indeterminado=sum(PEG=="Indeterminado"),No_PEG=sum(PEG=="No PEG"))
# Tabla de casos exportada por 05, usada como referencia para S3.
r <- read.csv(ruta("T4_casos_rop_eg_ge32.csv"))
control("Referencia T4",nrow(r),12)
i <- match(r$id_rn,filter(g,rop_cualquier_ojo==1)$id_rn)
stopifnot(!anyNA(i), !anyDuplicated(i))
C <- C[i,]
control("Coincidencias de EG y peso",sum(abs(C$EG-r$eg)<1e-8 & C$Peso==r$peso),12)
C <- mutate(C,Caso=row_number(),.before=1)
guardar(C,"C_S3")
guardar(D,"C_S4")
