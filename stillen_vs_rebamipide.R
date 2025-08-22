#https://cran.r-project.org/web/packages/netmeta/netmeta.pdf
#install.packages("netmeta")
library(netmeta)

#https://cran.r-project.org/web/packages/meta/meta.pdf
#install.packages("meta")
library(meta)


##1. Data set-up
ana_data
#studlab : Study no
#treat1 , treat2 : Two treatment groups
#TE :  Treatment effects (=Risk Difference) 
#seTE :  Standard errors
#treat1_E, treat2_E : Number of events
#treat1_N, treat2_N : Number of observations


##2. Network-analysis Model 
netmeta_analysis <-netmeta(TE, seTE, treat1, treat2, studlab, data=ana_data, sm="OR",
                           reference="Rebamipide", common=FALSE, random=TRUE, sep.trts = " vs ")
#1) Network plot
netgraph(netmeta_analysis)

#2) Network Model Summary
summary(netmeta_analysis) 

#3) Consistency test
decomp.design(netmeta_analysis) #global approach
netsplit(netmeta_analysis) #local approach

#4) forest plot 
forest(netmeta_analysis, ref="Rebamipide", digits = 2, xlab="Odds Ratio",
       rightlabs = c("OR", "95% CI"))  


##3. Meta-analysis Model
meta_analysis <- metabin(event.e = ana_data$treat1_E, 
                         event.c = ana_data$treat2_E,
                         n.e = ana_data$treat1_N, n.c = ana_data$treat2_N,
                         data = ana_data,
                         sm = "OR",  # Odds Ratio
                         method = "Inverse",  
                         studlab = ana_data$studlab,  
                         reference = "Rebamipide",
                         common = F, random = T) 

#1) Funnel Plot
funnel(meta_analysis, studlab = TRUE)