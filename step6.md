---
title: "ipwstep6"
date: "February 5, 2018"
output: pdf_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

# Results:


## Try to run the simulation in the CRTgeeDR paper:

![Simulation in Melanie's paper](c:/R/ipw/aa.png)



![Simulation in Melanie's paper with cluster effects ](c:/R/ipw/bb.png)

The low coverage rate of "IPW geepack with missing data and adjusted for it" may come from the low convergence rate. 

**The code I used to add cluster effects **

I changed the code and added cluster effects in it. 

```{R echo=FALSE}

##### Setting values for simulation
eta<-c(-0.5,0.3,0.4,0.4,0.00,0.00,1.0)
etamiss<-c(4.0,-0.3,-0.8,-0.8,0.00,0.00,1)
family<-"binomial"
rho.comm<-0.05
n.comm<-100
comm.sizes<-100

### CLUSTER LEVEL COVARIATES
comm.covars<-data.frame(seq(1,n.comm))

```

```{R}

### Missing ICC to variance
missing_icc=function(rho){
  sigma=(pi^2/3)/(1/rho-1)
  return(sigma)
}

##### Setting values for simulation
eta<-c(-0.5,0.3,0.4,0.4,0.00,0.00,1.0)
etamiss<-c(4.0,-0.3,-0.8,-0.8,0.00,0.00,1)
family<-"binomial"
rho.comm<-0.05
n.comm<-100
comm.sizes<-100


### CLUSTER CORRELATION
rand.unif<-runif(n.comm)
rand.unif.miss<-runif(n.comm)
scale<-(1-rho.comm)
comm.covars["comm.effect.corr"]<-(1/scale)*
                log(sin(scale*pi*rand.unif)/sin(scale*pi*(1-rand.unif)))
comm.covars["comm.effect.corr.miss"]<-rnorm(n.comm,0,missing_icc(0.05))

###


```




## Simulation with Hossain's models

The true effects I used is: 1.32

### Scenario 1:

Data generation model: $\pi_{ijl}=exp(1+1.36 i +x_{ijl}+\delta_{ij})$

Missing model: $logit(R_{ijl}=0|Y_{ij},X_{ij})=-1.34 + X_{ijl}+i$

Independent working correlation matrix 

```{r include=FALSE}
### draw a nice table
setwd("C:/Users/apple/Documents")
table=read.csv('ipw9992.csv')
#mis5=read.csv('ipw9995.csv')

table[,4:6]=round(table[,4:6],3)

methods=c('IPW1','IPW2','IPW1_CLU','IPW2_CLU')
methods=rep(methods,4)

num=c()
num2=c()
for(i in 1:4){
  n=2*i-1
  n=n*10
  for(j in (n-9):n){
    num=c(num,j)
  }
  n2=2*i
  n2=n2*10
  for(j2 in (n2-9):n2){
    num2=c(num2,j2)
  }
}
table_ind=table[num,]
table_exch=table[num2,]

rownames(table_ind)=NULL
rownames(table_exch)=NULL

draw=function(t){
  
  if(t==1){table=table_ind}
  if(t==2){table=table_exch}

non_index=c()
stab_index=c()
cca=c()

for(i in 1:4){
  cca=c(cca,(1+i*10-10):(2+i*10-10))
  non_index=c(non_index,(3+i*10-10):(6+i*10-10))
  stab_index=c(stab_index,(7+i*10-10):(10+i*10-10))
}

cca=table[cca,]
cca=cca[,c(2,3,7:11)]
cca=cbind(Methods=rep(c('UCRA','CRA'),4),cca)
subset(cca, select=c(2,3,1,4:8))

non=table[non_index,]
rownames(non)=NULL
colnames(non)[1]='Methods'
non[,1]=methods

stab=table[stab_index,]
rownames(stab)=NULL
colnames(stab)[1]='Methods'
stab[,1]=methods

final=cbind(non,stab)
if(t==1){sub=final[,c('mis','k','true_ind','misp')]}
if(t==2){sub=final[,c('mis','k','true_ex','misp')]}

final=final[,-c(2:6,12:17)]
final <- subset(final, select=c(1,2,7,3,8,4,9,5,10,6,11))

names=rep(c('No','stab'),5)
names=c('Methods',names)
colnames(final)=names
final=cbind(sub,final)

zero=c()
for(i in 1:16){
  if(i%%4!=1){zero=c(zero,i)}
}
final[zero,2:4]=''
return(list(cca=cca,final=final))

}

library(knitr)
library(xlsx)
library(kableExtra)
```
  
**Table 1: The results of unadjusted CRA and adjusted CRA in scenario 1**
```{r echo=FALSE}

resu=draw(1)
cca=resu$cca

cca=subset(cca,select = c(2,1,4:8))
colnames(cca)[3:7]=c('Est','MCSD','SD','coverage','non_con')

#rownames(cca)=NULL

xs <- knitr::kable(cca, "latex") 
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
add_header_above(xs, c(" "," "," "," "," "," "," "," "))%>%
group_rows("k=25, m=25", 1, 2) %>%
  group_rows("k=25, m=50", 3, 4) %>%
  group_rows("k=50, m=25", 5, 6) %>%
  group_rows("k=50, m=50", 7, 8) 
 
```
UCRA: unadjusted complete record analysis. CRA: adjusted complete record analysis. Est: the Average estimate. MCSD: Monte Carlo sd.

**Table 2: The results of IPWs in scenario 1**
```{r echo=FALSE}

resu=draw(1)
final=resu$final

colnames(final)[3]='True'
final=final[,-2]
colnames(final)[5:14]=rep(c('No','Stab'),5)

final0=final
final0[5:8,]=final[9:12,]
final0[9:12,]=final[5:8,]

xs <- knitr::kable(final0, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" "," "," "," " = 1, "Est" = 2,"MCSD"=2,'SD'=2,'coverage'=2,'non_con'=2)) %>%
group_rows("k=25, m=25", 1, 4) %>%
  group_rows("k=25, m=50", 5, 8) %>%
  group_rows("k=50, m=25", 9, 12) %>%
  group_rows("k=50, m=50", 13, 16) 
 
```

* No: without weight adjustment. 

* stab: with weight stabilization.

* IPW1: ipw by using packages geepack and lme4, without cluster effects. IPW2: ipw by using package CRTgeeDR,  without cluster effects.  IPW1_CLU: ipw by using packages geepack and lme4, with cluster effects. IPW2_CLU: ipw by using package CRTgeeDR,  with cluster effects.  


### Scenario 2:

Data generation model: $\pi_{ijl}=exp(1+1.36 i +x_{ijl}+\delta_{ij})$; 

Missing model: (with cluster effects)   $logit(R_{ijl}=0|Y_{ij},X_{ij})=-1.34 + X_{ijl}+i+\theta_{ij}$,$\theta_{ij} \sim N(0,0.4)$  

Exchangeable working correlation matrix

**Table 3: The results of unadjusted CRA and adjusted CRA in scenario 2**
```{r echo=FALSE}

resu=draw(2)
cca=resu$cca

cca=subset(cca,select = c(2,1,4:8))
colnames(cca)[3:7]=c('Est','MCSD','SD','coverage','non_con')
#rownames(cca)=NULL

xs <- knitr::kable(cca, "latex") 
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
add_header_above(xs, c(" "," "," "," "," "," "," "," "))%>%
group_rows("k=25, m=25", 1, 2) %>%
  group_rows("k=25, m=50", 3, 4) %>%
  group_rows("k=50, m=25", 5, 6) %>%
  group_rows("k=50, m=50", 7, 8) 
 
```

**Table 4: The results of IPWs in scenario 2**
```{r echo=FALSE}

resu=draw(2)
final=resu$final

colnames(final)[3]='True'
final=final[,-2]
colnames(final)[5:14]=rep(c('No','Stab'),5)

final0=final
final0[5:8,]=final[9:12,]
final0[9:12,]=final[5:8,]

xs <- knitr::kable(final0, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" "," "," "," " = 1, "Est" = 2,"MCSD"=2,'SD'=2,'coverage'=2,'non_con'=2)) %>%
group_rows("k=25, m=25", 1, 4) %>%
  group_rows("k=25, m=50", 5, 8) %>%
  group_rows("k=50, m=25", 9, 12) %>%
  group_rows("k=50, m=50", 13, 16) 
 
```


### Scenario 3:

Data generation model: S1 $\pi_{ijl}=exp(1+1.36 i +x_{ijl}+\delta_{ij})$

Missing model (with cluster effects): $logit(R_{ijl}=0|Y_{ij},X_{ij})=-1.8 + X_{ijl}+i+\theta_{ij}$

Independent working correlation matrix 




```{r include=FALSE}
### draw a nice table
setwd("c://R/718")
#table=read.csv('ipw9992.csv')
table=read.csv('ipwwhy9995.csv')

table[,4:6]=round(table[,4:6],3)

methods=c('IPW1','IPW2','IPW1_CLU','IPW2_CLU')
methods=rep(methods,4)

num=c()
num2=c()
for(i in 1:4){
  n=2*i-1
  n=n*10
  for(j in (n-9):n){
    num=c(num,j)
  }
  n2=2*i
  n2=n2*10
  for(j2 in (n2-9):n2){
    num2=c(num2,j2)
  }
}
table_ind=table[num,]
table_exch=table[num2,]

rownames(table_ind)=NULL
rownames(table_exch)=NULL

draw=function(t){
  
  if(t==1){table=table_ind}
  if(t==2){table=table_exch}

non_index=c()
stab_index=c()
cca=c()

for(i in 1:4){
  cca=c(cca,(1+i*10-10):(2+i*10-10))
  non_index=c(non_index,(3+i*10-10):(6+i*10-10))
  stab_index=c(stab_index,(7+i*10-10):(10+i*10-10))
}

cca=table[cca,]
cca=cca[,c(2,3,7:11)]
cca=cbind(Methods=rep(c('UCRA','CRA'),4),cca)
subset(cca, select=c(2,3,1,4:8))

non=table[non_index,]
rownames(non)=NULL
colnames(non)[1]='Methods'
non[,1]=methods

stab=table[stab_index,]
rownames(stab)=NULL
colnames(stab)[1]='Methods'
stab[,1]=methods

final=cbind(non,stab)
if(t==1){sub=final[,c('mis','k','true_ind','misp')]}
if(t==2){sub=final[,c('mis','k','true_ex','misp')]}

final=final[,-c(2:6,12:17)]
final <- subset(final, select=c(1,2,7,3,8,4,9,5,10,6,11))

names=rep(c('No','stab'),5)
names=c('Methods',names)
colnames(final)=names
final=cbind(sub,final)

zero=c()
for(i in 1:16){
  if(i%%4!=1){zero=c(zero,i)}
}
final[zero,2:4]=''
return(list(cca=cca,final=final))

}

library(knitr)
library(xlsx)
library(kableExtra)
```
  

**Table 5: The results of unadjusted CRA and adjusted CRA in scenario 3**
```{r echo=FALSE}

resu=draw(1)
cca=resu$cca

cca=subset(cca,select = c(2,1,4:8))
colnames(cca)[3:7]=c('Est','MCSD','SD','coverage','non_con')

cca0=cca
cca0[3:4,]=cca[5:6,]
cca0[5:6,]=cca[3:4,]

xs <- knitr::kable(cca0, "latex") 
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
add_header_above(xs, c(" "," "," "," "," "," "," "," "))%>%
group_rows("k=25, m=25", 1, 2) %>%
  group_rows("k=25, m=50", 3, 4) %>%
  group_rows("k=50, m=25", 5, 6) %>%
  group_rows("k=50, m=50", 7, 8) 
 
```

UCRA: unadjusted complete record analysis. 

CRA: adjusted complete record analysis. 

Est: the Average estimate. 

MCSD: Monte Carlo sd.

True effects: 1.32

**Table 6: The results of IPWs in scenario 3**
```{r echo=FALSE}

resu=draw(1)
final=resu$final

colnames(final)[3]='True'
final=final[,-2]
colnames(final)[5:14]=rep(c('No','Stab'),5)

final0=final
final0[5:8,]=final[9:12,]
final0[9:12,]=final[5:8,]

final0=final0[,c(1,3:14)]
xs <- knitr::kable(final0, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" "," "," " = 1, "Est" = 2,"MCSD"=2,'SD'=2,'coverage'=2,'non_con'=2)) %>%
group_rows("k=25, m=25", 1, 4) %>%
  group_rows("k=25, m=50", 5, 8) %>%
  group_rows("k=50, m=25", 9, 12) %>%
  group_rows("k=50, m=50", 13, 16) 
 
```



### Scenario 4:

Data generation model: S1 $\pi_{ijl}=exp(1+1.36 i +x_{ijl}+\delta_{ij})$

Missing model (with cluster effects): $logit(R_{ijl}=0|Y_{ij},X_{ij})=-1.8 + X_{ijl}+i+\theta_{ij}$

Exchangeable working correlation matrix


**Table 7: The results of unadjusted CRA and adjusted CRA in scenario 4**
```{r echo=FALSE}

resu=draw(2)
cca=resu$cca

cca=subset(cca,select = c(2,1,4:8))
colnames(cca)[3:7]=c('Est','MCSD','SD','coverage','non_con')

cca0=cca
cca0[3:4,]=cca[5:6,]
cca0[5:6,]=cca[3:4,]

xs <- knitr::kable(cca0, "latex") 
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
add_header_above(xs, c(" "," "," "," "," "," "," "," "))%>%
group_rows("k=25, m=25", 1, 2) %>%
  group_rows("k=25, m=50", 3, 4) %>%
  group_rows("k=50, m=25", 5, 6) %>%
  group_rows("k=50, m=50", 7, 8) 
 
```

**Table 8: The results of IPWs in scenario 4**
```{r echo=FALSE}

resu=draw(2)
final=resu$final

colnames(final)[3]='True'
final=final[,-2]
colnames(final)[5:14]=rep(c('No','Stab'),5)

final0=final
final0[5:8,]=final[9:12,]
final0[9:12,]=final[5:8,]

final0=final0[,c(1,3:14)]
xs <- knitr::kable(final0, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" "," "," " = 1, "Est" = 2,"MCSD"=2,'SD'=2,'coverage'=2,'non_con'=2)) %>%
group_rows("k=25, m=25", 1, 4) %>%
  group_rows("k=25, m=50", 5, 8) %>%
  group_rows("k=50, m=25", 9, 12) %>%
  group_rows("k=50, m=50", 13, 16) 
 
```


### Fan's demo

```{R echo=FALSE}


setwd('c://R//ipw//data//fan')
fan2=read.csv('ipwfan2.csv')
fan2[,1]=c('UCRA','CRA','IPW1','IPW2','IPW1_CLU','IPW2_CLU','stab_IPW1','stab_IPW2','stab_IPW1_CLU','stab_IPW2_CLU')
rownames(fan2)=NULL
colnames(fan2)=c('Method','Bias','MCSD','SD','Coverage','Noncon','Bias','MCSD','SD','Coverage','Noncon')


xs <- knitr::kable(fan2, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" ", "Independent" = 5,'Exchangeable'=5)) 


```



```{R echo=FALSE}


setwd('c://R//ipw//data//fan')
fan2=read.csv('ipwfan5.csv')
fan2[,1]=c('UCRA','CRA','IPW1','IPW2','IPW1_CLU','IPW2_CLU','stab_IPW1','stab_IPW2','stab_IPW1_CLU','stab_IPW2_CLU')
rownames(fan2)=NULL
colnames(fan2)=c('Method','Bias','MCSD','SD','Coverage','Noncon','Bias','MCSD','SD','Coverage','Noncon')


xs <- knitr::kable(fan2, "latex")
# Add a row of header with 3 columns on the top of the table. The column
# span for the 2nd and 3rd one are 5 & 6.
#add_header_above(x, c(" ", "Group 1" = 5, "Group 2" = 6))
add_header_above(xs, c(" ", "Independent" = 5,'Exchangeable'=5)) 


```


## Some questions

#### 1. Warning

What does this warning mean? Is that important?

" In -alpha.new/((1 - alpha.new) * (1 + (diag.vec - 1) *  ... :
  Recycling array of length 1 in array-vector arithmetic is deprecated.
  Use c() or as.vector() instead."
  

```{R include=FALSE}
library(lme4)
library(CRTgeeDR)

one_group3=function(mis,s,i,k,mm,seed=123,psi){
  set.seed(seed)
  if(s==1){b0=1;b1=1.36;b2=1}
  if(s==3){b0=1;b1=1.36;b2=0.588}
  ## parameters
  sigma_b=sqrt(0.2)
  mu_x=0
  sigma_alpha=sqrt(0.18)
  sigma_u=sqrt(3.37)
  
  phi=1
  x=matrix(0,k,mm+5*(mm/25))
  y=matrix(0,k,mm+5*(mm/25))
  pi=matrix(0,k,mm+5*(mm/25))
  deltas=matrix(0,k,mm+5*(mm/25))
  cluster=matrix(0,k,mm+5*(mm/25))
  r=matrix(0,k,mm+5*(mm/25))
  mis_clu=matrix(0,k,mm+5*(mm/25))
  groups=matrix(i,k,mm+5*(mm/25))
  for(kk in 1:k){
    delta=rnorm(1,0,sigma_b)
    alpha=rnorm(1,mu_x,sigma_alpha)
    m=round(runif(1,mm-5*(mm/25),mm+5*(mm/25)))
    # print(m)
    cluster[kk,]=kk
    sigma_icc=missing_icc(0.05)
    clu=rnorm(1,0,sqrt(sigma_icc))
    # print(m)
    mis_clu[kk,]=clu
    for(j in 1:m){
      u=rnorm(1,0,sigma_u)
      deltas[kk,j]=delta
      x[kk,j]=u+alpha
      pi[kk,j]=expit(b0+b1*i+b2*x[kk,j]+delta)
      y[kk,j]=rbinom(1,1,pi[kk,j])
    }
  }
  #r=expit(psi+phi*x)
  # Different missingness generation models, 6 scenarios
  if(mis==1){r=expit(psi+phi*x)}
  if(mis==2){r=expit(psi+phi*x+groups)}
  if(mis==3){r=expit(psi+phi*x+groups+x*groups)}
  if(mis==4){r=expit(psi+phi*x+mis_clu)}
  if(mis==5){r=expit(psi+phi*x+groups+mis_clu)}
  if(mis==6){r=expit(psi+phi*x+groups+x*groups+mis_clu)}
  return(list(x=x,y=y,pi=pi,r=r,cluster=cluster,delta=deltas))
}

#psi=-1.8 missing =30%
# combine two intervention arm
data_gene3=function(k,m,s,mis,seed=123,psi){
  set.seed(seed)
  # step1:
  a1=one_group3(i=1,k=k,m=m,seed=seed,mis=mis,s=s,psi=psi)
  a0=one_group3(i=0,k=k,m=m,seed=seed,mis=mis,s=s,psi=psi)
  # step2
  b1=data.frame(x=c(a1$x),y=c(a1$y),r=c(a1$r),cluster=c(a1$cluster),delta=c(a1$delta))
  R=c()
  for(i in 1:dim(b1)[1]){
    R[i]=rbinom(1,1,b1$r[i])
  }
  b1$R=R
  b1$arm=1
  b1$cluster=b1$cluster+k
  b0=data.frame(x=c(a0$x),y=c(a0$y),r=c(a0$r),cluster=c(a0$cluster),delta=c(a0$delta))
  R=c()
  for(i in 1:dim(b0)[1]){
    R[i]=rbinom(1,1,b0$r[i])
  }
  b0$R=R
  b0$arm=0
  # step3:
  data=rbind(b0,b1)
  data0=data[data$x!=0,]
  return(data0)
}

```


```{R include=FALSE}
library(CRTgeeDR)
library(lme4)

# expit function
expit=function(x){y=exp(x)/(1+exp(x));return(y)}


s=1;k=50;m=50;tt=123;mis=2
d1=data_gene3(s=s,k=k,m=m,seed=tt,mis=mis,psi=-1.8)
d2=d1
d2$y=ifelse(d2$R==1,NA,d2$y)
d3=data.frame(y=d2$y,x=d2$x,cluster=d2$cluster,arm=d2$arm,missing=d2$R)
      
## calculate weights
logs=glm(missing ~ x+arm, data = d3,
                   family = binomial(link='logit'))
 
weight=1/expit(predict(logs))
d3$weight=weight

#CRTgeeDR 1.
# model.weights formula:
m1=geeDREstimation(formula=y~x+arm,
                                           id="cluster" , data = d3,
                                           nameMISS='missing',nameY='y',
                                           nameTRT='arm',
                                           model.weights=I(missing==0)~x+arm,
                                           family =  binomial("logit"),
                                           corstr = "independence")

m2=geeDREstimation(formula=y~x+arm,
                                           id="cluster" , data = d3,
                                           nameMISS='missing',nameY='y',
                                           nameTRT='arm',
                                           model.weights=I(missing==1)~x+arm,
                                           family =  binomial("logit"),
                                           corstr = "independence")
m3=geeDREstimation(formula=y~x+arm,
                                           id="cluster" , data = d3,
                                           nameMISS='missing',nameY='y',
                                           nameTRT='arm',
                                           weights=d3$weight,
                                           family =  binomial("logit"),
                                           corstr = "independence")

summary(m1)
summary(m2)
summary(m3)
library(geepack)
library(CRTgeeDR)
library(lme4)
library(mfx)

```

#### 2. True value

The ways to calculate the true values

##### 1. Generate a large data set

```{R}

# calculate the true effect in fan's demo
true<-function(n,m.bar=50){
  # cluster size
  m<-round(runif(n,m.bar-10,m.bar+10))
  N<-sum(m)
  cluster<-rep(1:n,m)
  
  # outcome generation
  t<-rep(0,n)
  t[sample(1:n,n/2)]<-1
  t.rep<-rep(t,m)
  alpha<-rep(rnorm(n,0,0.18),m)
  x<-alpha+rnorm(N,0,0.5)
  delta<-rep(rnorm(n,0,0.2),m)
  p.out<-plogis(1.36*t.rep+x+delta)
  y<-rbinom(N,1,p.out)
  
  # analysis of complete data
  model<-geeglm(y~t.rep,family=binomial,id=cluster,corstr = "exchangeable")
  return(summary(model)$coef[2,1])
}

```


```{R}
for(i in 1:10){
  print(true(1000,50))
}
```

We can see that the results is not stable. This may be not a good method


##### 2. Mimick the method in CRTgeeDR paper

$OR_k=\frac{E(Y_{ij}=1|A_i=1)/E(Y_{ij}=0|A_i=1)}{E(Y_{ij}=1|A_i=0)/E(Y_{ij}=0|A_i=0)}$ 

The mean OR is $\frac{1}{R} \sum_{k=1}^{R} OR_k$, where R is the number of replication

The marginal intervention effect is log(OR)

```{R}

#s=1;k=25;m=25;mis=2
#OR=c()
#for(i in 1:1000){
#  print(i)
#  d1=data_gene3(s=s,k=k,m=m,seed=i*10,mis=mis,psi=-1.8)
#  p11=mean(plogis(1+1.36*d1$arm+d1$x+d1$delta)[d1$arm==1])
#  p10=mean(plogis(1+1.36*d1$arm+d1$x+d1$delta)[d1$arm==0])
#  betaTRUE.emp=(p11/(1-p11))/(p10/(1-p10))
#  OR=c(OR,betaTRUE.emp)
#}

OR=2.417754
print(OR)
print(log(OR))
```

##### 3. R packages

```{R}
library(mfx)
margin=probitmfx(y~x+arm+(1|cluster),data=d1)
margin$mfxest['arm',1]

exp(margin$mfxest['arm',1])

#means=c()
#means2=c()
#for(i in 1:1000){
#   print(i)
#   d1=data_gene3(s=s,k=k,m=m,seed=i*10,mis=mis,psi=-1.8)
#   margin=probitmfx(y~x+arm+(1|cluster),data=d1)
#   means=c(means,margin$mfxest['arm',1])
#   means2=c(means2,exp(margin$mfxest['arm',1]))
#}
means = 0.1933148
means2= 1.213664
print(means)
print(exp(means))
print(means2)

```

