# Borrower Heterogeneity in Agency MBS Prepayment:
# A Clustering and Survival Analysis
#
# Author : Jeonghwan Yoon (jeonghwan.yoon.kr@gmail.com)
# Paper  : https://papers.ssrn.com/sol3/papers.cfm?abstract_id=7824158
#
# Analysis script. See README.md for the data sources, the expected folder
# layout and known limitations (in particular: k-means is run without a fixed
# seed, so cluster numbering can differ from the paper between runs).

#0. library----

# if (!require('fredr')) install.packages('fredr'); library('fredr')
if (!require('data.table')) install.packages('data.table'); library('data.table')
if (!require('dplyr')) install.packages('dplyr'); library('dplyr')
if (!require('tidyverse')) install.packages('tidyverse'); library('tidyverse')
if (!require('janitor')) install.packages('janitor'); library('janitor')
if (!require('ggplot2')) install.packages('ggplot2'); library('ggplot2')
if (!require('lubridate')) install.packages('lubridate'); library('lubridate')
if (!require('plotly')) install.packages('plotly'); library('plotly')
if (!require('purrr')) install.packages('purrr'); library('purrr')
if (!require('magrittr')) install.packages('magrittr'); library('magrittr')
if (!require('zoo')) install.packages('zoo'); library('zoo')
if (!require('tidyr')) install.packages('tidyr'); library('tidyr')
if (!require('magrittr')) install.packages('magrittr'); library('magrittr')
if (!require('DT')) install.packages('DT'); library('DT')
if (!require('ggpubr')) install.packages('ggpubr'); library('ggpubr')
if (!require('flextable')) install.packages('flextable'); library('flextable')
# if (!require('sjPlot')) install.packages('sjPlot'); library('sjPlot')
if (!require('gridExtra')) install.packages('gridExtra'); library('gridExtra')
if (!require('flextable')) install.packages('flextable'); library('flextable')
if (!require('officer')) install.packages('officer'); library('officer')
if (!require('scales')) install.packages('scales'); library('scales')
if (!require('vroom')) install.packages('vroom'); library('vroom')
if (!require('fst')) install.packages('fst'); library('fst')
if (!require('readxl')) install.packages('readxl'); library('readxl')
if (!require('rvest')) install.packages('rvest'); library('rvest')
if (!require('data.table')) install.packages('data.table'); library('data.table')
if (!require('cluster')) install.packages('cluster'); library('cluster')
# if (!require('factoextra')) install.packages('factoextra'); library('factoextra')




#0. basic setting---------
library(broom); library(ggsci)

## plot theme shared by all figures
gglayer_theme <- list(
  theme_minimal(),
  theme(legend.position='bottom',
        plot.title=element_text(size=16,
                                hjust=0.5),
  ),
  scale_color_startrek(),
  scale_fill_startrek(name='')
)

library(survminer);library(survival)



##0.1 folder and function ---------

## define saving location
save_loc <-  'output/'


src_file_dir <- 'data/raw/'

rawdata_processed_loc <- 'data/processed/'

aux_data_loc <- 'data/aux/'

for (d in c(save_loc, rawdata_processed_loc)) dir.create(d, recursive=TRUE, showWarnings=FALSE)

## define functions

fn_stat_num_smry <- 
  function(df,x){
    txt_x <- deparse(substitute(x))
    df <- setDT(df)
    df[!is.na(get(x)),.(num=round(sum(as.numeric(get(x))*orig_upb)/sum(orig_upb),3), 
                        median=median(get(x)),
                        u25=quantile(get(x),probs=0.25),
                        u75=quantile(get(x),probs=0.75),variable=str_remove_all(txt_x,'\\"')
    ), 
    by=list(var1=orig_date,var2=orig_date)]
  }



fn_convert_date <- function(x){
  y <- case_when(str_count(x)==5~paste0('010',x),
                 TRUE~paste0('01',x)
  )
  y <- dmy(y)
  
}


fn_saveToList <- function(x) {
  x <- deparse(substitute(x))
  pattern1 <- mget(ls(.GlobalEnv,pattern=x),envir=.GlobalEnv)
  save_loc <- save_loc
  file_nm <- paste0(x,'.rds')
  loc <- paste0(save_loc,file_nm)
  saveRDS(pattern1,
          file=loc)
}


fn_grphSave <- function(z) {
  x <- deparse(substitute(z))
  save_loc <-save_loc
  file_nm <- paste0(x,'.png')
  loc <- paste0(save_loc,file_nm)
  ggsave(z,
         device='png',
         file=loc,
         dpi=300)
}
gc()

##0.2 process raw data file ---------

### Set up a function to read in the Loan Performance files

lppub_files <- read.fst(paste0(src_file_dir,'2014Q3.fst'))

colnames(lppub_files) <- tolower(colnames(lppub_files))

#
#
# #
# lppub_files <- read.fst('lppub_files.fst')
# #
setDT(lppub_files, key='loan_id')
# #
# # ### convert vars as date with first date of month
vars_date <- c('act_period',colnames(lppub_files)[grepl('dt$',colnames(lppub_files))],
               colnames(lppub_files)[grepl('dte$',colnames(lppub_files))],
               colnames(lppub_files)[grepl('date$',colnames(lppub_files))])
#
fn_convert_date <- function(x) {
  # NA check and convert
  if_else(
    is.na(x),
    '',
    paste0(substr(x, 3, 6), substr(x, 1, 2), "01")
  )
}
#
#
#
lppub_files <- setDT(lppub_files, key='loan_id')
lppub_files <-  lppub_files[, (vars_date) := lapply(.SD, fn_convert_date), .SDcols = vars_date]
lppub_files <-  lppub_files[, (vars_date) := lapply(.SD, function(x)ymd(x)), .SDcols = vars_date]
#
#
data_cols <- names(lppub_files)
#
lppub_files_cnt_nas <- data.table(
  names=data_cols,
  narows=sapply(lppub_files[,..data_cols], function(x)sum(is.na(x)))
    )
gc()

lppub_files_cnt_nas <- lppub_files_cnt_nas %>%
  mutate(tot_row=nrow(lppub_files),
         na_pct=round(narows/tot_row,4)) %>%
  arrange(desc(na_pct))

unnessary_cols <- lppub_files_cnt_nas %>%
  filter(na_pct==1)

lppub_files <- lppub_files %>%
  select(-unnessary_cols$names)

write.fst(lppub_files,paste0(src_file_dir,'lppub_files.fst'))
#
str(lppub_files)
#

# write.fst(lppub_files,paste0(rawdata_processed_loc,'lppub_files.fst'))
#
# rm(lppub_files)
#
# gc()

### save first row of each account as acq, last row of each account as last_status


#
# lppub_files <- read.fst(paste0(src_file_dir,'lppub_files.fst'))
#
# lppub_files <- setDT(lppub_files, key='loan_id')

acq_file <- lppub_files[, .SD[1], by = loan_id]

write.fst(acq_file,paste0(rawdata_processed_loc,'acq_file.fst'))



last_status_file <-  lppub_files[, .SD[.N], by = loan_id]

write.fst(last_status_file,paste0(rawdata_processed_loc,'last_status_file.fst'))


acq_file <- read.fst(paste0(rawdata_processed_loc,'acq_file.fst'))

setDT(acq_file,key='loan_id')
last_status_file <- read.fst(paste0(rawdata_processed_loc,'last_status_file.fst'))
setDT(last_status_file,key='loan_id')


#1. process file ----

##1.1 loan and col char----

##1.2 termination reasons----
###by zb dte, zero_bal_code
cnt_zb_dte <- last_status_file[zero_bal_code != '', .(zb_cnt = .N), by = 'zb_dte']

 # last_status_file <- read.fst('last_status_file.fst') %>% 
 #   setDT(.,key='loan_id')
 
cnt_zb_orig_code <- last_status_file[!zero_bal_code == '', .(zb_cnt = .N), by = list(zero_bal_code,zb_dte)] %>% 
  dcast(zb_dte~zero_bal_code) %>% 
  mutate_if(is.numeric, function(x)replace_na(x,0)) %>% 
  adorn_totals('col', name='prepaid_total') %>% 
  arrange(-desc(zb_dte)) %>% 
  mutate(prepaid_invol=prepaid_total-`01`,
           total=nrow(last_status_file),
         remain_beg=ifelse(row_number()==1, total, total-lag(cumsum(prepaid_total))),
         ratio_prepaid=round(prepaid_total/remain_beg,6),
         ratio_prepaid_invol=round(prepaid_invol/remain_beg,6)
  )

last_status_file[,.N,by='zero_bal_code']


####description of zerobalance code(zero_bal_code)
####01 = Prepaid or Matured
# 02 = Third Party Sale
# 03 = Short Sale
# 06 = Repurchased
# 09 = Deed-in-Lieu; REO Disposition
# 15 = Non Performing Note  Sale
# 16 = Reperforming Note Sale
# 96 = Removal (non-credit  event)

###only zero_bal_code with code '01' be the voluntary prepayment

##let codes without '01' and non blank value '02' which means forced prepayment and assign '99' for blank 
last_status_file <- last_status_file[,`:=`(zero_bal_code_deem=case_when(is.na(zero_bal_code) | zero_bal_code==''~ '99',
                                                                        !zero_bal_code=='01'~ '02',
                                                                        TRUE~'01')
)
 ]

last_status_file[,.N,by='zero_bal_code_deem']

last_status_file <- last_status_file[, `:=`(
  # Calculate the month difference between orig_date and zb_dte
  loan_age_zb = interval(orig_date, zb_dte) %/% months(1)
)]



##1.3 estimated income and collateral value----




# Calculate monthly payment
last_status_file <- last_status_file[, `:=`(monthly_payment = round(orig_upb * (orig_rate / 12 / 100) / 
     (1 - (1 + (orig_rate / 12 / 100))^(-orig_term)),0))]

# calulate borrowers annual income and collateral value

last_status_file <- last_status_file[, `:=`(
  est_incm = round((monthly_payment / (dti / 100))*12,0),                # Estimated income
  est_col_val = round(orig_upb / (oltv / 100),0)                   # Estimated collateral value
)]

# make enter exit vector that calculate month passed to event date of trunc date
trunc_date <- unique(max(last_status_file$zb_dte, na.rm=T))

last_status_file <- last_status_file[,`:=`(zb_dte_deem=case_when(zb_dte=='' | is.na(zb_dte)~ trunc_date %m+% months(1), 
                                                                 TRUE~zb_dte))]
last_status_file <- last_status_file[,`:=`(enter=0,
                                           exit=interval(orig_date, zb_dte_deem) %/% months(1),
                                           event=case_when(!grepl('\\d+',zero_bal_code)~0,
                                                           TRUE~1),
                                           event_comp=case_when(!grepl('\\d+',zero_bal_code)~0,
                                                           grepl('02',zero_bal_code_deem)~2,
                                                           TRUE~1))]





write.fst(last_status_file, paste0(rawdata_processed_loc,'last_status_file.fst'))



###select cols necessary for analysis and remove na data to produce data_analysis
necessary_cols <- 
  c('loan_id','orig_rate','orig_upb','orig_date','state','oltv','dti','cscore_b','zb_dte','zb_dte_deem','zero_bal_code','zero_bal_code_deem',
    'loan_age_zb','monthly_payment','est_incm','est_col_val',
    'first_flag','purpose','mi_pct','mi_type','occ_stat','enter','exit','event','event_comp')


###check existence that will be component for the estimation
###ltv, dti will be component
nas_ltvdti <- 
  last_status_file %>% 
  filter(is.na(orig_upb)|is.na(orig_rate)|is.na(orig_date)|is.na(oltv)|is.na(dti)|is.na(cscore_b)) 

nrow(nas_ltvdti) ##numbers are trivial remove those accounts

###involountary prepayment

competing_risk_accts <- 
  last_status_file %>% 
  filter(zero_bal_code_deem=='02') 

nrow(competing_risk_accts) ##numbers are trivial remove those accounts

##no hpi areas
other_st_loan <- 
  last_status_file %>% 
  filter(state %in% c('GU','PR','VI')) 




data_analysis <- last_status_file %>% 
  select(necessary_cols) %>% 
  filter(!loan_id %in% nas_ltvdti$loan_id & !zero_bal_code_deem=='02' & !state %in% c('GU','PR','VI'))  ##removed accounts having na value in dti,. 



write.fst(data_analysis, paste0(rawdata_processed_loc,'data_analysis.fst'))

sampled_data <- data_analysis[loan_id %in% sample(unique(loan_id), 1000)]

write.csv(sampled_data, paste0(rawdata_processed_loc,'sampled_data.csv'))

###2.1.1.1 descriptive statistics----------
fn_cut_by_numsize <- 
  function(df) {
    df %>% 
      mutate_if(is.numeric, function(x)case_when(x<10~as.character(round(x,3)),
                                                 x<100~as.character(round(x,1)),
                                                 TRUE~as.character(trunc(x)))
      )
  }



data_analysis_long <- data_analysis %>% 
  select(loan_id,orig_rate,orig_upb,oltv,dti,est_col_val,est_incm,exit) %>% 
  melt(id.var=c('loan_id'))

tormd_mean_stats <- 
  data_analysis_long %>% 
  group_by(variable) %>% 
  summarize(mean=mean(value, na.rm=T),
            median=median(value,na.rm=T),
            u25=quantile(value,probs=0.25),
            u75=quantile(value,probs=0.75)) 


#2 clustering ----

##2.1 clustering----------
####select numerical variables enable K means clustering

cols_cluster_feature <- 
  c('loan_id','orig_rate','orig_upb','oltv','dti','est_incm','est_col_val')

###review data variability to check na/nan values
tmp <- data_analysis %>%
  select(cols_cluster_feature) %>% 
  melt(.) %>% 
  group_by(variable) %>% 
  summarize(na= sum(is.na(value)),
            nan=sum(is.nan(value)),
            min=min(value, na.rm=T),
            max=max(value, na.rm=T),
            q01=quantile(value,probs=0.01, na.rm=T),
            q99=quantile(value,probs=0.99, na.rm=T))


###2.1.1. Find optimal number of cluster by applying silhouette method---------------

###standardize data 
fn_dat_convert_cluster <- 
  function(df){
    dat_cluster <- df%>% 
      select(loan_id,cols_cluster_feature) %>% 
      mutate_if(is.numeric, function(x)(x-mean(x, na.rm=T))/sd(x, na.rm=T)) %>% 
      filter_all(function(x)!x==Inf) %>% 
      ungroup()
  }

data_cluster_analysis <- data_analysis %>% 
  fn_dat_convert_cluster(.)


data_cluster_analysis %>% 
  melt(.) %>% 
  group_by(variable) %>% 
  summarize(nacnt=sum(is.na(value)))

####apply silhoutte method to find optimal number of cluster

kmeans_cluster_all <- list()

kmeans_cluster_rslt <- list()

cluster_cols_test <- ncol(data_cluster_analysis)-1



for (i in 1:cluster_cols_test){
  kmeans_cluster_all[[i]] <-  kmeans(data_cluster_analysis[,-1],centers = i, nstart=20)$cluster
  dat_cluster_stdze_assigned <- data_cluster_analysis %>%
    mutate(cluster=kmeans_cluster_all[[i]])
  
  set.seed(1472)
  
  sample_sil_datus <- dat_cluster_stdze_assigned %>%
    group_by(cluster) %>%
    sample_frac(0.10) ####sample 10% from each cluster considering process capacity

  
  clusters_ussil <- sample_sil_datus$cluster
  
  sil_score_datus_smpl <-cluster::silhouette(clusters_ussil, dist(sample_sil_datus[,-1]))
  
  tmp <- data.frame(sil_score_datus_smpl) %>%
    mutate(cluster_cnt=i)
  
  kmeans_cluster_rslt[[i]]=tmp
  
  rm(dat_cluster_stdze_assigned,sample_sil_datus,clusters_ussil,sil_score_datus_smpl,tmp)
  
  gc()
  
}


kmeans_cluster_rslt <- kmeans_cluster_rslt[-1]

kmeans_cluster_rslt <- do.call(rbind,kmeans_cluster_rslt)

sil_score_datus_smpl <-
  kmeans_cluster_rslt %>%
  group_by(cluster_cnt,cluster) %>%
  summarize(sil_dif=sum(sil_width)/n())

sil_score_datus_mean <-
  sil_score_datus_smpl %>%
  group_by(cluster_cnt) %>%
  summarize(sil=sum(sil_dif)/cluster_cnt) %>%
  filter(!duplicated(sil))  

tormd_etc_sil_score_datus_mean <- sil_score_datus_mean

max_sil <- sil_score_datus_mean %>% ungroup() %>% 
  filter(sil==max(sil)) %>% 
  .$cluster_cnt 

sil_score_us_cluster<- ggplot(sil_score_datus_mean, aes(x=cluster_cnt, y=sil))+
  geom_line()+geom_point()+
  geom_point(data=sil_score_datus_mean %>%
               filter(cluster_cnt==max_sil),
             aes(x=cluster_cnt,y=sil),
             color="red",
             size=4,
             shape=21)+
  scale_y_continuous(limits=c(0.2,0.35), breaks=seq(0.2,0.35,by=0.05))+
  labs(y='Silhoutte Coefficient',x='Number of Clusters')+
  gglayer_theme



png(file=paste0(paste0(save_loc,"sil_score_us_cluster.png")), width=2200, height=1800, res=300)
print(sil_score_us_cluster)
dev.off()

####note: no seed is set before kmeans(), so cluster labels can differ between runs
####2.1.1.1 assign cluster to original dataset(data_analysis)-----------
kmeans_cluster_assign <-   kmeans(data_cluster_analysis[,-1],centers = max_sil, nstart=20)

data_analysis <- data_analysis %>%
  mutate(cluster=kmeans_cluster_assign$cluster) 

### 2.1.2 cluster statistics-----------

#### mean value
fn_cluster_mean_stat <- function(list, yn){
  data_analysis$tot <-  'tot'
  yn <- deparse(substitute(yn))
  yn_list <- if(yn=='cluster'){data_analysis$cluster} else{data_analysis$tot}
  cluster_stat <- setDT(data_analysis)[,list(cnt=.N,
                                                       mean_orig_rate=mean(orig_rate),
                                                       mean_oltv=mean(oltv),
                                                       mean_dti=mean(dti),
                                                       mean_orig_upb=mean(orig_upb),
                                                       mean_est_col_val=mean(est_col_val),
                                                       mean_estincm=mean(est_incm)
  ),
  by=eval(yn)]
  cluster_stat_pmt <- setDT(data_analysis)[event==1  ,list(cnt_paid=.N,
                                                                           avg_month=mean(exit )),
                                                     by=eval(yn)]
  cluster_stat <- setDT(cluster_stat, key=yn)
  cluster_stat_pmt <- setDT(cluster_stat_pmt, key=yn)
  
  cluster_stat <- cluster_stat[cluster_stat_pmt]
  #   merge(cluster_stat,cluster_stat_pmt, by=yn)
  # cluster_stat <- merge(cluster_stat,custer_stat_nofile, by=yn)
}




stat_cluster_mean <- fn_cluster_mean_stat(data_analysis, cluster) %>% 
  rbind(
    fn_cluster_mean_stat(data_analysis, tot) %>% 
          dplyr::rename(cluster='tot')
    ) %>% 
  mutate(pct_paid=round((cnt_paid/cnt)*100,1)
  )%>% 
  mutate_if(is.numeric,function(x)round(x,2))

tormd_stat_cluster_mean <- stat_cluster_mean
#### mean value

dat_us_num_cols_melt <- 
  data_analysis %>% 
  select(loan_id,cluster, cols_cluster_feature) %>% 
  melt(id.var=c('loan_id','cluster')) 

cluster_us_quantile_stat <- 
  dat_us_num_cols_melt %>% 
  group_by(variable) %>% 
  mutate(qualtile_cls=case_when(value<quantile(value,probs=0.1)~"very_low",
                                value<quantile(value,probs=0.33)~"low",
                                value<quantile(value,probs=0.67)~"med",
                                value<quantile(value,probs=0.90)~"high",
                                TRUE~"very_high")) %>% 
  group_by(cluster,variable,qualtile_cls) %>% 
  summarize(cnt=n()) %>% 
  group_by(cluster,variable) %>% 
  mutate(pct=round(cnt/sum(cnt)*100,1)) %>% 
  dcast(cluster+variable~qualtile_cls,value.var='pct') %>% 
  select(cluster,variable,very_low,low,med,high,very_high)

#### cluster ridge plot

# library(ggridges)
# 
# dat_us_num_cols_melt_noextreme <- dat_us_num_cols_melt %>% 
#   group_by(variable,cluster) %>% 
#   filter(value>quantile(value,probs=0.01) & value<quantile(value,probs=0.99))
# 
# plot_us_ridge_list <- list()
# 
# 
# dat_us_num_cols_melt_quant <- 
#   dat_us_num_cols_melt %>% 
#   group_by(variable) %>% 
#   summarize(low1=quantile(value,probs=0.01),
#             high1=quantile(value,probs=0.99)) %>% 
#   mutate(label=case_when(variable=='orig_rate'~"Loan Rate",
#                          variable=='orig_upb'~"Origination Amount",
#                          variable=='oltv'~"LTV",
#                          variable=='dti'~"DTI",
#                          variable=='estpropval'~"Estimated collateral value",
#                          TRUE~"Estimated borrower's income"))
# 
# for (i in 1:nrow(dat_us_num_cols_melt_quant)){
#   value_test <- dat_us_num_cols_melt_quant$variable[i]
#   
#   
#   
#   tmp <- ggplot(dat_us_num_cols_melt %>% 
#                   filter(variable==dat_us_num_cols_melt_quant$variable[i]), 
#                 aes(x=value,y=as.factor(cluster), group=cluster))+
#     scale_x_continuous(limits=c(dat_us_num_cols_melt_quant$low1[i],dat_us_num_cols_melt_quant$high1[i]))+
#     gglayer_theme+
#     labs(y='',x=dat_us_num_cols_melt_quant$label[i])+
#     geom_density_ridges(stat='binline',
#                         scale=0.9, alpha=0.8, draw_baseline=F,bins=20)
#   
#   plot_us_ridge_list[[i]] <- tmp
# }
# 
# names(plot_us_ridge_list) <- dat_us_num_cols_melt_quant$variable
# 
# library(patchwork)
# 
# ridgeplot_us_cluster <- (plot_us_ridge_list[[1]]|plot_us_ridge_list[[2]])/(plot_us_ridge_list[[3]]|plot_us_ridge_list[[4]])/(plot_us_ridge_list[[5]]|plot_us_ridge_list[[6]])
# fn_grphSave(ridgeplot_us_cluster)

##other cluster statistics

###first flag
dat_first_flag <- data_analysis[,.SD[1], by='loan_id'] %>% 
  select(loan_id,first_flag,mi_pct,mi_type,cluster)

dat_first_flag <- dat_first_flag %>% 
  mutate(mi_pct=replace_na(mi_pct,0))

cluster_etc_stat <- 
  dat_first_flag %>% 
  group_by(cluster,first_flag) %>% 
  summarize(cnt=n()) %>% 
  dcast(cluster~first_flag) %>% 
  mutate(first_y_pct=Y/(N+Y)) %>% 
  select(cluster,first_y_pct) %>% 
  left_join(
    data_analysis %>% 
      group_by(cluster,mi_type) %>% 
      summarize(cnt=n()) %>% 
      dcast(cluster~mi_type) %>% 
      mutate(mi_pct=1-`NA`/(`1`+`2`+`NA`),
             mi_pct=replace_na(mi_pct,0)
      ) %>% 
      select(cluster,mi_pct),
    by='cluster') %>% 
  left_join(
    data_analysis %>% 
      group_by(cluster,purpose) %>% 
      summarize(cnt=n()) %>% 
      dcast(cluster~purpose) %>% 
      mutate(purpose_refi=R/(C+P+R),
             purpose_purchase=P/(C+P+R)) %>% 
      select(cluster,purpose_refi,purpose_purchase)
  ) %>% 
  left_join(
    data_analysis %>% 
      group_by(cluster) %>% 
      summarize(median_cscore=median(cscore_b)) 
  )

tormd_cluster_etc_stat <- cluster_etc_stat

#3 survival analysis ----
###single

survfit_single <- survfit(Surv(exit,event)~1, data=data_analysis) 


survfit_single_smrytb <- data.frame(
                      time=survfit_single$time,
                      haz=1-survfit_single$surv)

tormd_survfit_single_smrytb <- survfit_single_smrytb

plot_cluster_single <- ggsurvplot(survfit_single, 
                                    xlim=c(0,120),
                                    break.time.by=36,
                                    data=data_analysis, 
                                    pval=T,
                                    legend.ncol=2,
                                    conf.int=F,
                                    risk.table=T,
                                    risk.table.height=0.35,
                                    tables.theme=theme_survminer())+gglayer_theme


png(file=paste0(paste0(save_loc,"plot_cluster_single.png")), width=2200, height=1800, res=300)
print(plot_cluster_single)
dev.off()


###cluster

###kmsurvival


cluster_survfit <- survfit(Surv(exit,event)~cluster, data=data_analysis) 

plot_cluster_survival <- ggsurvplot(cluster_survfit, 
                                    xlim=c(0,120),
                                    break.time.by=36,
                                       data=data_analysis, 
                                       pval=T,
                                       legend.ncol=2,
                                       conf.int=F,
                                       risk.table=T,
                                    risk.table.height=0.35,
                                    tables.theme=theme_survminer())+gglayer_theme


plot_cluster_survival
png(file=paste0(paste0(save_loc,"plot_cluster_survival.png")), width=2200, height=1800, res=300)
print(plot_cluster_survival)
dev.off()

tormd_clustersurvfit_regtb <- cluster_survfit
  
###coxph



cluster_survfit_coxph <- coxph(Surv(exit,event)~factor(cluster), data=data_analysis)%>% 
  tidy(.,exp=T) %>% 
  mutate_if(is.numeric, function(x)round(x,4)) %>% 
  mutate(p.value=sprintf('%.4f',p.value),
         term=sub('(^.*?\\)+)(.*$)','\\2',term))


tormd_clustersurvfit_regtb <- cluster_survfit_coxph

#4 parametric regression ----

##4.1 prepare data with time varying covariates(14.3q)------
####time varying covarites(hpi, mortgage_rat)
new_mortgage_rat_ts <-
  read_excel(paste0(aux_data_loc,'us30yr_mortgage_rat.xlsx')) %>% 
  mutate(basis_dy=ymd(paste0(format(basis_dy,'%Y%m'),'01'))) %>% 
  filter(!is.na(basis_dy)) %>% 
  group_by(basis_dy) %>% 
  summarize(us_rat=mean(us_rat)) 




dat_hp_us <-
  fread(paste0(aux_data_loc,'us_hpi.csv')) %>%
  filter(grepl('^\\w{2}$',place_id) & grepl('all',hpi_flavor) & hpi_type=='traditional') %>%
  mutate(ymd=ymd(paste0(yr,as.character(sprintf('%02d',as.numeric(period)*3)),'01'))
  )

dat_hp_us_all <-
  data.table(state=unique(dat_hp_us$place_id))


min_dy <- ymd(20140701)

dat_hp_us_state <- dat_hp_us_all[,.(state=state,
                            basis_dy=seq(min_dy, max(dat_hp_us$ymd), by='1 months')),
                         by=1:nrow(dat_hp_us_all)] %>%
  left_join(dat_hp_us %>%
              select(place_id,ymd,index_nsa)
            , by=c('state'='place_id','basis_dy'='ymd')) %>%
  group_by(state) %>%
  arrange(-desc(basis_dy)) %>%
  mutate(index_nsa=na.spline(index_nsa)) %>%
  group_by(state) %>%
  mutate(hpi=index_nsa/index_nsa[basis_dy==min_dy])


## 4.2. expand data to accomodate time varying covarites------

kmeans_time_varying_dat <-
  data_analysis %>%
  select(loan_id,cluster,orig_date,zb_dte) %>%
  setDT(.,key='loan_id') 

max_zb_dte <- unique(max(kmeans_time_varying_dat$zb_dte, na.rm=T))


kmeans_time_varying_dat <- kmeans_time_varying_dat[,.(loan_id=loan_id,
                                                            basis_dy=seq(orig_date,max_zb_dte, by='1 months' )),
                                                         by=1:nrow(kmeans_time_varying_dat)]


kmeans_time_varying_dat <- merge(kmeans_time_varying_dat,
                                 data_analysis %>%
                                      select(loan_id,cluster,state,orig_rate,zb_dte,zero_bal_code) %>%
                                      setDT(.,key='loan_id'),by='loan_id', all.x=T)

kmeans_time_varying_dat <- merge(kmeans_time_varying_dat,
                                 dat_hp_us_state %>%
                                      ungroup() %>%
                                      mutate(basis_dy=basis_dy %m-% months(1)) %>% ##to make realistic take lag for info data
                                      select(basis_dy,state,index_nsa),
                                    by=c('basis_dy','state'),all.x=T)

kmeans_time_varying_dat <- merge(kmeans_time_varying_dat,
                                    new_mortgage_rat_ts %>%
                                      select(basis_dy,us_rat) %>%
                                      mutate(basis_dy=basis_dy %m-% months(1)),  ##to make realistic take lag for info data
                                    by='basis_dy',all.x=T)



kmeans_time_varying_dat <- setDT(kmeans_time_varying_dat, key='loan_id')[
  ,psp:=round((orig_rate-us_rat)/orig_rate,5)
]
kmeans_time_varying_dat <- setorder(kmeans_time_varying_dat,loan_id,basis_dy)

kmeans_time_varying_dat <- kmeans_time_varying_dat[,index_chg_pct:=round((index_nsa/index_nsa[1]-1)*100,3), by='loan_id']


kmeans_time_varying_dat <- kmeans_time_varying_dat[,loan_age:=seq_len(.N), by='loan_id']
kmeans_time_varying_dat <- kmeans_time_varying_dat[,`:=`(enter=loan_age-1,
                                                               exit=loan_age), by='loan_id'][!psp==Inf &  !psp==-Inf]


kmeans_time_varying_dat <- kmeans_time_varying_dat[,event:=case_when(!grepl('\\d+',zero_bal_code)|basis_dy<zb_dte~0,
                                                                           zb_dte==basis_dy~1,
                                                                           TRUE~2),
                                                         by='loan_id']


## 4.3. define summary statistics for time varying covariates ------


  tmp_data_tv_stat <-  kmeans_time_varying_dat[!event=='2',.SD[loan_age==max(loan_age)],by=loan_id]
  tmp_data_tv_obs <-  kmeans_time_varying_dat %>% 
    filter(!event=='2') %>% 
    group_by(cluster) %>% 
    summarize(obs=n()) %>% 
    adorn_totals('row', name='Total')

  
  
  dat_stat_timevarying_tot <- tmp_data_tv_stat %>% 
    filter(!is.na(psp) & !is.na(index_chg_pct)) %>% 
    summarize(psp_q25=mean(psp),
              psp_median=quantile(psp,0.5),
              psp_q05=quantile(psp,0.05),
              psp_q25=quantile(psp,0.25),
              psp_q75=quantile(psp,0.75),
              psp_q95=quantile(psp,0.95),
              hpi_q25=mean(index_chg_pct),
              hpi_median=quantile(index_chg_pct,0.5),
              hpi_q05=quantile(index_chg_pct,0.05),
              hpi_q25=quantile(index_chg_pct,0.25),
              hpi_q75=quantile(index_chg_pct,0.75),
              hpi_q95=quantile(index_chg_pct,0.95)
    ) %>% 
    mutate(cluster='Total')

  dat_stat_timevarying <- tmp_data_tv_stat %>% 
    filter(!is.na(psp) & !is.na(index_chg_pct)) %>% 
    group_by(cluster) %>% 
    summarize(psp_q25=mean(psp),
              psp_median=quantile(psp,0.5),
              psp_q05=quantile(psp,0.05),
              psp_q25=quantile(psp,0.25),
              psp_q75=quantile(psp,0.75),
              psp_q95=quantile(psp,0.95),
              hpi_q25=mean(index_chg_pct),
              hpi_median=quantile(index_chg_pct,0.5),
              hpi_q05=quantile(index_chg_pct,0.05),
              hpi_q25=quantile(index_chg_pct,0.25),
              hpi_q75=quantile(index_chg_pct,0.75),
              hpi_q95=quantile(index_chg_pct,0.95)
    ) 
  
  tormd_desc_stat_time_varying <- data.table(
    rbind(dat_stat_timevarying_tot, dat_stat_timevarying) %>% 
    left_join(tmp_data_tv_obs, by='cluster') %>% 
    select(cluster,obs,everything()) 
  )
  
  tormd_desc_stat_time_varying <- tormd_desc_stat_time_varying[order(cluster=='Total')]
  
  ####regression coefficient function
  fn_para_covar <- 
    function(list){
      regression=list
      covar_txt=deparse(substitute(list))
      regression_tb <- data.frame(list$res) %>% 
        mutate_if(is.numeric, function(x)round(x,3))
      regression_stat <- data.frame(
        obs=regression$N,
        events=regression$events,
        AIC=regression$AIC,
        LogLike=regression$loglik
      ) %>% gather()
      df_res <- regression$res
      df_wald <- df_res[,1]/df_res[,4]
      Pval <- data.frame(pval=round(2*pnorm(-abs(df_wald)),5))
      list2 <- paste0('tormd_',covar_txt,'_regression_stat')
      list3 <- paste0('tormd_',covar_txt,'_P_val_for_covar')
      
      throw=list(list1=regression_tb,
                 list2=regression_stat,
                 list3=Pval
      )
      return(throw)
    }
  
  ###baseline hazard curve time series function
  fn_produce_ts_llogis <- function(list){
    coefs <- data.frame(list$res, row.names=NULL)
    scale_coef <- coefs$est[1]
    shape_coef <- coefs$est[2]
    psp_coef <- coefs$est[3]
    tmp_base_haz <- data.frame(
      time=c(1:360),
      scale=rep(scale_coef,360),
      shape=rep(shape_coef,360),
      psp=rep(psp_coef,360)
    ) %>% 
      mutate(pdf=((scale/shape)*((time/shape)^(scale-1)))/(1+(time/shape)^scale)^2,
             cdf=1/(1+(time/shape)^scale),
             hazard=1-((scale/shape)*((time/shape)^(scale-1)))/(1+(time/shape)^scale))
  }
  

  ## 4.4. conduct regression ------

  ## declare data by removing period subsequent to prepayment
  
  data_timevary_reg=kmeans_time_varying_dat[!event==2,]
  
  
  ## 4.4.1. all set ------
  
    
  library(flexsurv)

  reg_result_parametric_all <-  flexsurvreg(Surv(enter,exit,event)~psp+index_chg_pct, data=data_timevary_reg, dist='llogis')
  
  reg_tb_parametric_all <- fn_para_covar(reg_result_parametric_all)

  tormd_reg_tb_parametric_all<- reg_tb_parametric_all$list1
  
  tormd_reg_tb_parametric_all_aic<- reg_tb_parametric_all$list2
  
  
  
  reg_ts_parametric_all <-  fn_produce_ts_llogis(reg_result_parametric_all)
  
  ## 4.4.2. cluster set ------
  
  ####REGRESSION
  panel_reg_result_cluster <- list()
  
  max_cluster_cnt <- unique(max(data_timevary_reg$cluster))
  
  for (i in 1:max_cluster_cnt){
    panel_reg_result_cluster[[i]] <-  flexsurvreg(Surv(enter,exit,event)~psp+index_chg_pct, data=data_timevary_reg %>% filter(cluster==i),
                                                  dist='llogis')
  }
  
  names(panel_reg_result_cluster)=NULL
  
  names(panel_reg_result_cluster)=paste0('cluster_',1:max_cluster_cnt)
  
  
  ####REGRESSION TABLE
  
  para_panel_reg_result<- lapply(panel_reg_result_cluster,fn_para_covar)
  
  
  tmp_reg_variable <- list()

  for (i in 1:length(para_panel_reg_result)){
    tmp_reg_variable[[i]]=data.frame(para_panel_reg_result[[i]]$list1) %>% 
      mutate(grp=paste0('cluster_',i),
             variable=rownames(.))
  }
  

  reg_tb_parametric_cluster <- rbindlist(tmp_reg_variable) %>% 
    select(variable,everything())%>% 
    mutate(cluster=str_extract(grp, '\\d$')) %>% 
    select(-grp) %>% 
    select(cluster,everything())
  
  tormd_parametric_reg_variable_us_cluster_selectedset <- reg_tb_parametric_cluster 
  ####BASELINE HAZARD CURVE
  
  
  reg_ts_parametric_cluster <-  lapply(panel_reg_result_cluster,fn_produce_ts_llogis)
  
  reg_result_ts <- rbindlist(reg_ts_parametric_cluster, idcol='grp')
  
  
  tmp_reg_ts_tot <- reg_ts_parametric_all %>% 
    mutate(grp='tot')
  
  tmp_reg_ts_cluster_all <- rbind(reg_result_ts, tmp_reg_ts_tot) %>%
    group_by(grp) %>% 
    mutate(max_pdf=max(pdf),
           max_month=time[pdf==max_pdf],
           cdf_12=round(cdf[time==24],2),
           cdf_36=round(cdf[time==48],2),
           cdf_60=round(cdf[time==72],2),
           text=paste0(max_month,"/",round(max_pdf*100,2)),
           hazard_text=paste(cdf_12,cdf_36,cdf_60,sep="/"))
  
  
  gr_parametric_baseline_hazard<- ggplot(tmp_reg_ts_cluster_all %>% filter(time<121), aes(x=time, y=pdf, group=grp,color=grp))+
    geom_line()+
    gglayer_theme
  
  fn_grphSave(gr_parametric_baseline_hazard)
  
  
  gr_parametric_cdf<- ggplot(tmp_reg_ts_cluster_all %>% filter(time<121), aes(x=time, y=cdf))+
    geom_line()+
    geom_text(size=5,
              mapping=aes(x=80,y=0.85,label=hazard_text))+
    facet_wrap(~grp, ncol=3)+
    gglayer_theme
  
  
  ## 5. save result objects (all objects prefixed tormd) ------
  
  fn_saveToList(tormd)
  
  
