# Figure 1. Mutually exclusive exclusions from the validated cohort.
m <- leer_v2("ROP_neonatos_maestra")
undilated <- with(m,rop_cualquier_ojo%in%0 & (grepl("NO DILATAD",peor_od_texto)|grepl("NO DILATAD",peor_oi_texto)))
ref_date <- m$fn + 28
period <- ref_date >= as.Date("2019-12-01") & ref_date <= as.Date("2024-06-30")
visits <- sum(q$id_rn %in% m$id_rn[period])
ex <- c(sum(period & m$eg>=37),sum(period & is.na(m$rop_cualquier_ojo)),sum(period & undilated))
stopifnot(all(period==m$en_estudio),sum(period)==488,visits==sum(m$n_consultas[period]),
          all(ex==c(23,1,1)),sum(period)-sum(ex)==nrow(p),nrow(p)==463,
          all(!m$pob_criterios[undilated]),all(tabulate(groups,3)==c(415,32,16)),
          sum(tabulate(groups,3))==nrow(p))
flow <- data.frame(Stage=c("Recorded ophthalmologic visits within the study period","Infants identified",
  "Gestational age ≥37 weeks","Ocular anomaly","Eye that could not be examined",
  "Infants included in the analysis","Severe ROP","Non-severe ROP","No documented ROP"),
  N=c(visits,sum(period),ex,nrow(p),rev(tabulate(groups,3))))
save(flow,"Figure_1_flow")
ink <- "#193951"
flowplot <- function(){
 grid.newpage()
 box <- function(x,y,w,h,txt,fill="#E8F2F6",fg=ink,sz=10){
   grid.rect(x,y,w,h,gp=gpar(fill=fill,col=ink,lwd=1))
   grid.text(txt,x,y,gp=gpar(fontsize=sz,col=fg,fontface="bold",lineheight=1.18))
 }
 line <- function(x,y,X,Y,arr=TRUE) grid.lines(c(x,X),c(y,Y),gp=gpar(col=ink,lwd=1.4),
       arrow=if(arr)grid::arrow(length=unit(2,"mm"),type="closed") else NULL)
 box(.29,.91,.52,.12,sprintf("Recorded ophthalmologic visits\nwithin the study period, n = %d",visits))
 line(.29,.85,.29,.77)
 box(.29,.71,.52,.12,"Infants identified, n = 488")
 line(.29,.65,.29,.39)
 line(.29,.52,.565,.52)
 grid.rect(.767,.52,.404,.32,gp=gpar(fill="white",col=ink))
 grid.text("Excluded (n = 25)",.59,.63,just="left",gp=gpar(col=ink,fontface="bold",fontsize=10))
 grid.text("Gestational age ≥37 weeks (23)\nOcular anomaly (1)\nEye that could not be examined (1)",.59,.50,just="left",gp=gpar(col=ink,fontsize=8.9,lineheight=1.7))
 box(.29,.33,.52,.12,"Infants included in the analysis,\nn = 463",ink,"white")
 line(.29,.27,.29,.215,FALSE)
 line(.17,.215,.83,.215,FALSE)
 for(x in c(.17,.5,.83)) line(x,.215,x,.155)
 box(.17,.095,.30,.12,"Severe ROP\nn = 16","#FBE9E3",sz=9.5)
 box(.5,.095,.30,.12,"Non-severe ROP\nn = 32","#DFF2F1",sz=9.5)
 box(.83,.095,.30,.12,"No documented ROP\nn = 415","#EFF2F4",sz=9.5)
}
# Figure 2. Keep each infant within the recorded completed week.
plotdata <- data.frame(week=floor(p$eg),weight=p$peso,status=factor(groups,levels=1:3,
  labels=c("No documented ROP (415)","Non-severe ROP (32)","Severe ROP (16)")))
set.seed(20261215)
plotdata$x <- plotdata$week+runif(nrow(p),.04,.96)
plotdata <- arrange(plotdata,status)
fig <- ggplot(plotdata,aes(x,weight))+
 geom_vline(xintercept=32,linetype=2,colour=ink,linewidth=.45)+
 annotate("segment",x=33,xend=33,y=1500,yend=3300,linetype=3,linewidth=.55,colour=ink)+
 annotate("segment",x=33,xend=37,y=1500,yend=1500,linetype=3,linewidth=.55,colour=ink)+
 geom_point(aes(colour=status,shape=status,size=status),alpha=.88)+
 scale_shape_manual(values=c(16,17,18))+
 scale_colour_manual(values=c("#94A5B1","#006F80","#B93815"))+
 scale_size_manual(values=c(1.65,2.3,3.2))+
 scale_x_continuous(breaks=24:37,limits=c(23.9,37.1),expand=c(0,0))+
 scale_y_continuous(breaks=seq(500,3000,500),limits=c(400,3300),expand=c(0,0))+
 labs(x="Gestational age at birth (completed weeks)",y="Birth weight (g)",colour=NULL,shape=NULL,size=NULL,
 caption=" \n ")+ # Preserve the original two-line space below the legend.
 theme_classic(base_size=10)+theme(legend.position="bottom",legend.text=element_text(size=8.4),
 legend.key.width=unit(4,"mm"),panel.grid.major.y=element_line(colour="#E4E9ED",linewidth=.3),
 plot.caption=element_text(hjust=0,size=8,colour=ink),plot.margin=margin(9,10,9,9))
stopifnot(nrow(plotdata)==463,all(plotdata$weight>=400&plotdata$weight<=3300))
for (ext in c("png","tiff")) for (i in 1:2) {
 file <- dest(paste0("Figure_",i,".",ext))
 if(ext=="png") ragg::agg_png(file,width=180,height=125,units="mm",res=300,background="white") else
 ragg::agg_tiff(file,width=180,height=125,units="mm",res=300,background="white",compression="lzw")
 tryCatch(if(i==1) flowplot() else print(fig),finally=dev.off())
}
