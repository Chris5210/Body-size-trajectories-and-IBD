# 1. Cumulative incidence plots for birth weight (BW), body size at 10, and baseline BMI.
    plot_1  <-  function(time,status,risk,labs) {
      
      eval(parse(text = paste0("fit <- surv_fit(Surv(",time,",", status,") ~ ",risk, ", data = data_surv)")))
      
      p <- ggsurvplot(fit, data=data_surv,
                      fun = "event", size = 0.8, censor=F, risk.table = F, alpha=0.9,
                      xlim = c(40,90),break.x.by=5, 
                      ylim = c(0,0.015),break.y.by=0.005,
                      legend.labs = eval(parse(text =labs)))
      P1 <- p$plot +    
        labs(y = "Cumulative event rate\n", x = "Age (years)")+
        scale_y_continuous(label = scales::percent, breaks = seq(0, 0.015, 0.005), limits = c(0, 0.015), expand = c(0.001, 0.001)) +
        scale_x_continuous(limits=c(40, 90), breaks = seq(40, 90, 5), expand = c(0.02, 1)) +
        scale_color_manual(values=mycolor) + 
        theme(legend.position = c(0.25,0.8),
              plot.title = element_text(hjust = 0.2, vjust = 0),
              legend.title = element_blank(),
              panel.border = element_rect(fill=NA,color="black",linewidth = 0.5),
              panel.grid.major.x = element_blank(),
              panel.grid.minor.x = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.y = element_blank(),
              panel.background = element_blank(),
              axis.line.x = element_blank(),
              axis.line.y = element_blank(),
              axis.title.x = element_text(size=12,face="plain",color="black",vjust=1.5),
              axis.title.y = element_text(size=12,face="plain",color="black",vjust=0),
              axis.ticks.y = element_line(linewidth = 0.3),
              axis.ticks.x = element_line(linewidth = 0.3),
              axis.text.y = element_text(size=10,face="plain",color="black"),
              axis.text.x = element_text(size=10,face="plain",color="black"))
      
      return(P1) 
    }
    
    (ynames <- c("ycd","yuc"))
    (ytimes <- c("CD_time_all","UC_time_all"))
    (ystatus <- c("CD_occ","UC_occ"))
    
    # BW
    (xnames1 <- c(rep("BW_group",2)))
    (labs10 <- 'c("LBW","Normal birth weight","Macrosomia")')
    (labs1 <- list(rep(labs10,2)))
    s_list1 <- list()
    args <- list(time = ytimes ,status= ystatus, risk = xnames1,labs=labs1)

    data_surv <- data_label
    s_list1 <- pmap(args,plot_1) %>% set_names(ynames)

    # BS
    (xnames2 <- c(rep("Body_size",2)))
    (labs20 <- 'c("Thinner","About average","Plumper")')
    (labs2 <- c(rep(labs20,2)))
    
    s_list2 <- list()
    args2 <- list(time = ytimes ,status= ystatus, risk = xnames2,labs=labs2)

    data_surv <- data_label %>% filter(Body_size!="Unknown")
    s_list2 <- pmap(args2,plot_1) %>% set_names(ynames)

    # BMI
    (xnames3 <- c(rep("BMI_Group",2)))
    (labs30 <- 'c("Underweight", "Normal weight","Overweight","Obesity")')
    (labs3 <- c(rep(labs30,2)))
    
    s_list3 <- list()
    args3 <- list(time = ytimes ,status= ystatus, risk = xnames3,labs=labs3)

    data_surv <- data_label
    s_list3 <- pmap(args3,plot_1) %>% set_names(ynames)
	
    
# 2. Kaplan-Meier survival curves for body size trajectory and Polygenic Risk Score
    plot_2  <-  function(y,x,vjust,ylabel,pos) {
      fml <- as.formula(paste(y," ~ ", x))
      
      p <- survfit2(fml, data = traj_factor) %>% 
        ggsurvfit(size = 0.8,alpha=0.9)+
        add_risktable(risktable_stats = c("n.risk"),
                      risktable_height=0.2,
                      stats_label = list(n.risk = "Number at Risk"),
                      theme=theme_test()+
                        theme(plot.title = element_text(size=12),
                              axis.title = element_blank(),
                              axis.text.x = element_blank(),
                              axis.ticks.x=element_blank(),
                              axis.text.y = element_text(color="black",size=10)),
                      combine_groups=F)+
        
        labs(y = paste0("Probability of ",ylabel," survival"), x = "Age (years)")+
        scale_y_continuous(label = scales::percent, breaks = seq(0.975, 1, 0.005), limits = c(0.975, 1), expand = c(0.001, 0.001)) +
        scale_x_continuous(limits=c(40, 90), breaks = seq(40, 90, 5), expand = c(0.02, 1)) +
        scale_color_manual(values=mycolor) + 
        theme(legend.position = c(pos,0.3),
              plot.title = element_text(hjust = 0.2, vjust = 0),
              legend.title = element_blank(),
              legend.text = element_text(size=10,face="plain",color="black"),
              legend.background=element_rect(fill='transparent'),
              panel.grid.major.x = element_blank(),
              panel.grid.minor.x = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.y = element_blank(),
              panel.background = element_blank(),
              axis.title.x = element_text(size=14,face="plain",color="black",vjust=1.5),
              axis.title.y = element_text(size=14,face="plain",color="black",vjust=vjust),
              axis.ticks.y = element_line(linewidth = 0.3),
              axis.ticks.x = element_line(linewidth = 0.3),
              axis.text.y = element_text(size=12,face="plain",color="black"),
              axis.text.x = element_text(size=12,face="plain",color="black") )
      
      return(p)
    }
    
    mycolor <-  c('#4c96a1','#fabd4a','#764aa9','#f04e37','#2a4b92')

    # trajectory
    ynames1 <- c("ycd","yuc")
    ylabels1 <- c("CD","UC")
    xnames1 <- c("GROUP1","GROUP1")
    vjust1 <- c(0,0)
    pos1 <- c(0.1,0.1)
    Traj_KM_list <- list()
    args <- list(y = ynames1, x = xnames1, vjust=vjust1, ylabel=ylabels1, pos=pos1)
    Traj_KM_list <- pmap(args,plot_2) %>% set_names(ynames1)

    # RPS
    ynames2 <- c("ycd","yuc")
    ylabels2 <- c("CD","UC")
    xnames2 <- c("PRS_R_CD_Group","PRS_R_UC_Group")
    vjust2 <- c(7.5,7.5)
    pos2 <- c(0.2,0.2)
    PRS_KM_list <- list()
    args2 <- list(y = ynames2, x = xnames2, vjust=vjust2, ylabel=ylabels2, pos=pos2)
    PRS_KM_list <- pmap(args2,plot_2) %>% set_names(ynames2)

    
# 3. Competing risks regression models (Fine & Gray) for CD and UC.
    # CD
      crr.model_CD <- crr(formula = Surv(survival.time.CD, factor(event.type.CD)) ~ GROUP + Smoke_maternal + Breastfed + Age + Sex + Ethnic_group + Education +
                            Income + TDI_R_Group + Smoke + Drink + Act_group + HDS + Sleep_duration + Hypertension + T2D_INC + non_HDL_group + eGFR ,
                          data = data_analytical, failcode = 1)

    # UC
      crr.model_UC <- crr(formula = Surv(survival.time.UC, factor(event.type.UC)) ~ GROUP + Smoke_maternal + Breastfed + Age + Sex + Ethnic_group + Education +
                            Income + TDI_R_Group + Smoke + Drink + Act_group + HDS + Sleep_duration + Hypertension + T2D_INC + non_HDL_group + eGFR ,
                          data = data_analytical, failcode = 1)
