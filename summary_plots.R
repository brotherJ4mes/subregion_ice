#!/usr/bin/env Rscript
source('set_colors.R')

out_dir = '~/work/subregion_ice/manuscript/figures/'
file_in = 'data/all_years_sub_ice.txt'

#thresh = 10
ice = read.table(file_in)  # 
dts = as.Date(row.names(ice), format='%Y%m%d') # 
jfm = read.table('data/jfm.txt')
amic = read.table('data/amic.txt')
amic_dts = read.table('data/amic_dts.txt')
ice0 = read.table('data/ice_on.txt')
icef = read.table('data/ice_off.txt')

meta = read.table('data/meta.txt', sep='\t', head=T)
lks = meta$lake

# re-order lakes (Ont is handled differently to omit Niagara (no ice data)
lk_idx = c(grep('Sup', lks), grep('Mic', lks), grep('Hur', lks), grep('Eri', lks), which(grepl('Ont',meta$name)))
meta = meta[lk_idx,]
ice = ice[,lk_idx]
nsubs = length(lk_idx)
lks = lks[lk_idx]
lk_brks = c(0,max(grep('Sup',lks)), max(grep('Mic',lks)), max(grep('Hur',lks)), max(grep('Eri',lks)), max(grep('Ont',lks)))
#lk_brks = c(0,max(grep('Sup',lks)), max(grep('Mic',lks)), max(grep('Hur',lks)), max(grep('Eri',lks)), max(grep('Ont',lks)))

cidx = match(lks, unique(meta$lake))


odds = evens = rep(NA, length(cidx)*2)
odds[seq(1, length(odds), by=2)] = cidx
evens[seq(2, length(evens), by=2)] = cidx
volumes = meta$area*meta$depth/1e12 #v2
volumes = rep(volumes, each=2)
print(volumes)
#dupcidx = rep(cidx, each=2)

# barplot of JFM and amic
if(T){
#	x11()
	pdf(paste(out_dir, 'bar_jfm_amic_v2.pdf', sep='/'), width=24, h=8, pointsize=18)
	fill_col='ivory'

	means = rbind(apply(jfm, 2, mean), apply(amic, 2, mean))
	sig = rbind(apply(jfm, 2, sd), apply(amic, 2, sd))
	bar_centers = barplot(means, beside=T, ylim=c(0,100), col=pal[odds], border=pal[evens]) #v2
	#bar_centers = barplot(means, beside=T, ylim=c(0,100), col=pal[rep(cidx, each=2)]) # v1
	group_centers = apply(bar_centers, 2, mean)
	lk_brks = c(0,max(grep('Sup',lks)), max(grep('Mic',lks)), max(grep('Hur',lks)), max(grep('Eri',lks)), max(grep('Ont',lks)))
	brks_x = group_centers[lk_brks[-6]]+1.5
	grid(nx=NA, ny=NULL)
	#barplot(means, beside=T, ylim=c(0,100), add=T, axes=F)
	arrows(x0=bar_centers, x1=bar_centers, y0=pmax(means-sig,0), y1=pmin(means+sig,100), code=3, angle=90, length=.10, col='darkgrey')

	#axis(1, at=out[(round(lk_brks[-6] + diff(lk_brks)/2))+1], lab=unique(lks), line=3, lwd=0)
	#text(y=rep(-5,22), x=group_centers, lab=meta$code, col=c(pal[cidx]), xpd=T, cex=1.5)
	axis(1, at=brks_x, lab=NA, line=.25, tcl=-2,  lwd=0, lwd.ticks=1)
	axis(4, lab=NA)

	# ont
	#axis(1, at=c(6.5,20,36.5,51.5,62), lab=unique(lks), line=2, lwd=0)
	#axis(1, at=brks_x, lab=NA, line=2.5, tcl=-2,  lwd=0, lwd.ticks=1)
	#axis(4, lab=NA)
	legend('topright', legend=c('JFM','AMIC'), pt.bg=c('black','white'), pch=22, pt.cex=2, cex=1.5, inset=c(.01,.01), bg='white')
	dev.off()

}



if(T){ # stacked bar plots for duration
	#x11()
	mu0 = apply(ice0, 2, mean, na.rm=T)
	muf = apply(icef, 2, mean, na.rm=T)
	sd0 = apply(ice0, 2, sd, na.rm=T)
	sdf = apply(icef, 2, sd, na.rm=T)
	min0 = apply(ice0, 2, min, na.rm=T)
	minf = apply(icef, 2, min, na.rm=T)
	max0 = apply(ice0, 2, max, na.rm=T)
	maxf = apply(icef, 2, max, na.rm=T)
	mean_max_dt = apply(amic_dts, 2, mean)
	yat <- c(-30,1,32,60,91,121);
	ylabs <- c('Dec','Jan','Feb','Mar','Apr','May')

	xx = 1:nsubs

	# v1 with symbols
	pdf(paste(out_dir, 'bar_duration_v1.pdf', sep='/'), width=18, h=8, pointsize=16)
	par(mar=c(5,4,4,4))
	plot(x=1:nsubs, ylim=c(min(min0), max(maxf)), typ='n', xaxt='n', ylab=NA, xlab=NA, yaxt='n', las=3)
	abline(h=yat, lty='dotted', col='lightgrey')
	arrows(x=xx, x1=xx, y=mu0, y1=muf,   lwd=25, code=0, lend=3, col=pal[cidx]) #col='darkslategrey')

	# add mean AMIC date
	wid=.18;
	segments(x0=xx-wid, x1=xx+wid, y0=mean_max_dt, y1=mean_max_dt)
	#matplot(xx, cbind(min0,max0), pch=1, add=T, col=c('darkslategrey'))
	#matplot(xx, cbind(minf,maxf), pch=2, add=T, col=c('darkslategrey'))
	#1 = circ, 2=tri, 19=fillcirc, 17=filledtri
	ext_col = 'darkslategrey' # extrema color
	matplot(xx, min0, pch=17, add=T, col=ext_col)
	matplot(xx, max0, pch=19, add=T, col=ext_col)
	matplot(xx, minf, pch=2, add=T, col=ext_col)
	matplot(xx, maxf, pch=1, add=T, col=ext_col)
    legend('top', xpd=T, inset=-.15, horiz=T, pt.bg=ext_col, pt.cex=c(2,1,1,1,1,NA), cex=1,
		   legend=c('mean duration','earliest ice on','latest ice on', 'earliest ice off', 'latest ice off', 'mean AMIC date'),
		   pch=c(22,17,19,2,1,NA), col=c(NA,ext_col, ext_col, ext_col, ext_col,'black'), lty=c(NA,NA,NA,NA,NA,1))
	axis(1, at=xx, lab=meta$code, las=1, gap.axis=0, lwd=0)
	axis(side=2, at=yat, labels=F); axis(side=2, at=yat+15, labels=ylabs, tick=F)
	axis(side=4, at=yat, labels=F); axis(side=4, at=yat+15, labels=ylabs, tick=F)
	axis(1, at=lk_brks[2:5]+.5, lab=NA, line=.25, tcl=-2,  lwd=0, lwd.ticks=1)
	dev.off()

	# v2 with whiskers
#	pdf(paste(out_dir, 'bar_duration_v2.pdf', sep='/'), width=18, h=8, pointsize=16)
#	par(mar=c(5,4,4,4))
#	plot(x=1:nsubs, ylim=c(min(min0), max(maxf)), typ='n', xaxt='n', ylab=NA, xlab=NA, yaxt='n', las=3)
#	abline(h=yat, lty='dotted', col='lightgrey')
#	arrows(x=xx, x1=xx, y=mu0, y1=muf, lwd=25, code=0, lend=3, col=pal[cidx]) #'darkslategrey')
##	arrows(x=xx, x1=xx, y=min0, y1=max0, lwd=2, code=3, lend=3, angle=90, length=.1, col=rgb(1,0,0,.5))
##	arrows(x=xx, x1=xx, y=minf, y1=maxf, lwd=2, code=3, lend=3, angle=90, length=.1, col=rgb(0,0,1,.5))
##	arrows(x=xx, x1=xx, y=mu0-sd0, y1=muf+sdf, lwd=15, code=0, lend=3, col='grey')
#	arrows(x=xx, x1=xx, y=mu0-sd0, y1=mu0+sd0, lwd=1, code=3, lend=3, col='grey', angle=90, length=.1)
#	arrows(x=xx, x1=xx, y=muf-sdf, y1=muf+sdf, lwd=1, code=3, lend=3, col='grey', angle=90, length=.1)
#    #legend('top', xpd=T, inset=-.15, horiz=T, pt.bg='darkslategrey', pt.cex=c(2,1,1), cex=1,
#	axis(1, at=xx, lab=meta$code, las=1, gap.axis=0)
#	axis(side=2, at=yat, labels=F); axis(side=2, at=yat+15, labels=ylabs, tick=F)
#	axis(side=4, at=yat, labels=F); axis(side=4, at=yat+15, labels=ylabs, tick=F)
#
#	dev.off()

}
