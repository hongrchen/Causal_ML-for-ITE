## ---- Outcome-ITE plot --------
plot_outcome_ITE <- function(data.dev.rs, data.val.rs , x_lim = c(-0.5,0.5)){
p1 <- ggplot(data=data.dev.rs, aes(x=ITE, y=Y))+
  geom_point(aes(color=Treatment))+
  geom_smooth(aes(color=Treatment, fill=Treatment), method = "glm", method.args = list(family = "binomial"), alpha=0.5)+
  coord_cartesian(xlim=x_lim, ylim = c(0,1))+
  ylab("Outcome")+xlab("ITE")+
  scale_color_manual(values=c("N" = "orange", "Y" = "#36648B"), name="Treatment") +
  scale_fill_manual(values = c("N" = "orange", "Y" = "#36648B"), name="Treatment") +
  theme_minimal()+
  theme(
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),    # Removes plot background (outside the plot)
    text = element_text(size = 14),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

p2 <- ggplot(data=data.val.rs, aes(x=ITE, y=Y))+
  geom_point(aes(color=Treatment))+
  geom_smooth(aes(color=Treatment, fill=Treatment), method = "glm", method.args = list(family = "binomial"))+
  coord_cartesian(xlim=x_lim, ylim = c(0,1))+
  ylab("Outcome")+xlab("ITE")+
  scale_color_manual(values=c("N" = "orange", "Y" = "#36648B"), name="Treatment") +
  scale_fill_manual(values = c("N" = "orange", "Y" = "#36648B"), name="Treatment") +
  theme_minimal()+
  theme(
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),    # Removes plot background (outside the plot)
    text = element_text(size = 14),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

result <- ggarrange(p1, p2, 
          labels = c("a) Training Data", "b) Test Data"),
          label.x = 0, 
          label.y = 1.04,
          hjust = 0,
          vjust = 1,
          ncol = 1, nrow = 2, align = "v",
          common.legend = T)

return(result)
}

plot_outcome_ITE_1 <- function(data.dev.rs, data.val.rs , x_lim = c(-0.5,0.5)){
  p1 <- ggplot(data=data.dev.rs, aes(x=ITE, y=Y))+
    geom_point(aes(color=Treatment))+
    geom_smooth(aes(color=Treatment, fill=Treatment), method = "glm", method.args = list(family = "binomial"), alpha=0.5)+
    coord_cartesian(xlim=x_lim, ylim = c(0,1))+
    ylab("Outcome")+xlab("ITE")+
    scale_color_manual(values=c("N" = "orange", "Y" = "#36648B"),labels = c("N" = "No", "Y" = "Yes") , name="Treatment") +
    scale_fill_manual(values = c("N" = "orange", "Y" = "#36648B"),labels = c("N" = "No", "Y" = "Yes"), name="Treatment") +
    theme_minimal()+
    theme(
      panel.grid.major = element_blank(),  # Removes major grid lines
      panel.grid.minor = element_blank(),  # Removes minor grid lines
      panel.background = element_blank(),  # Removes panel background
      plot.background = element_blank(),    # Removes plot background (outside the plot)
      text = element_text(size = 14),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black")
    )
  
  p2 <- ggplot(data=data.val.rs, aes(x=ITE, y=Y))+
    geom_point(aes(color=Treatment))+
    geom_smooth(aes(color=Treatment, fill=Treatment), method = "glm", method.args = list(family = "binomial"))+
    coord_cartesian(xlim=x_lim, ylim = c(0,1))+
    ylab("Outcome")+xlab("ITE")+
    scale_color_manual(values=c("N" = "orange", "Y" = "#36648B"),labels = c("N" = "No", "Y" = "Yes"), name="Treatment") +
    scale_fill_manual(values = c("N" = "orange", "Y" = "#36648B"),labels = c("N" = "No", "Y" = "Yes"), name="Treatment") +
    theme_minimal()+
    theme(
      panel.grid.major = element_blank(),  # Removes major grid lines
      panel.grid.minor = element_blank(),  # Removes minor grid lines
      panel.background = element_blank(),  # Removes panel background
      plot.background = element_blank(),    # Removes plot background (outside the plot)
      text = element_text(size = 14),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black")
    )
  
  result <- ggarrange(p1, p2, 
                      labels = c("Training Data", "Test Data"),
                      label.x = 0, 
                      label.y = 1.04,
                      hjust = 0,
                      vjust = 1,
                      ncol = 1, nrow = 2, align = "v",
                      common.legend = T)
  
  return(result)
}



## ---- ITE histogram plot --------
plot_ITE_histogram <- function(test.results){
result <- ggplot() +
  geom_histogram(aes(x = test.results$data.dev.rs$ITE, fill = "ITE.dev"), 
                 binwidth = 0.005, alpha = 0.5) +
  geom_histogram(aes(x = test.results$data.val.rs$ITE, fill = "ITE.val"), 
                 binwidth = 0.005, alpha = 0.5) +
  xlab("Individualized Treatment Effect") +
  ylab("Frequency") +
  geom_vline(aes(xintercept = 0), color = "black", linetype = "dashed") +
  scale_fill_manual(name = "Group", 
                    labels = c("ITE.dev" = "Training Data", "ITE.val" = "Test Data"), 
                    values = c("orange", "#36648B")) +
  theme_minimal()+
  theme(
    legend.position.inside = c(.95, .95),
    legend.justification = c("right", "top"),
    legend.box.just = "right",
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),    # Removes plot background (outside the plot)
    text = element_text(size = 14),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )
return(result)
}

## ---- ITE density plot --------
plot_ITE_density <- function(test.results, true.data = simulated_full_data){
result <- ggplot()+
  geom_density(aes(x = test.results$data.dev.rs$ITE, fill = "ITE.dev", color = "ITE.dev"), alpha = 0.5, linewidth=1) +
  geom_density(aes(x = test.results$data.val.rs$ITE, fill = "ITE.val", color = "ITE.val"), alpha = 0.5, linewidth=1) +
  geom_density(aes(x = true.data$ITE_true, fill = "ITE.true", color = "ITE.true"), alpha = 0.1, linewidth=1) +
  #  geom_vline(aes(xintercept = mean(test.results$data.dev.rs$ITE)), 
  #             color = "orange", linetype = "dashed") +
  #  geom_vline(aes(xintercept = mean(test.results$data.val.rs$ITE)), 
  #             color = "#36648B", linetype = "dashed") +
  geom_vline(aes(xintercept = 0), color = "black", linetype = "dashed", linewidth=1) +
  xlab("Individualized Treatment Effect") +
  ylab("Density") +
  scale_color_manual(name = "Group", 
                     labels = c("ITE.dev" = "Training Data", "ITE.val" = "Test Data", "ITE.true" = "True Data"), 
                     values = c("ITE.dev"= "orange", "ITE.val" = "#36648B", "ITE.true"= "lightgreen")) +
  scale_fill_manual(name = "Group", 
                    labels = c("ITE.dev" = "Training Data", "ITE.val" = "Test Data", "ITE.true" = "True Data"), 
                    values = c("ITE.dev"= "orange", "ITE.val" = "#36648B", "ITE.true"= "lightgreen")) +
  theme_minimal()+
  theme(
    legend.position.inside = c(1, 1),
    legend.justification = c("right", "top"),
    legend.box.just = "right",
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),    # Removes plot background (outside the plot)
    text = element_text(size = 14),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )
return(result)
}


## ---- ITE Density Plot by Treatment and Control Groups --------
plot_ITE_density_tx_ct <- function(data = test.results$data.dev.rs){
result <- ggplot(data = data) +
  geom_density(aes(x = ITE, fill = Treatment, color = Treatment), alpha = 0.5, linewidth=1) +
  geom_vline(aes(xintercept = 0), color = "black", linetype = "dashed", linewidth=1) +
  xlab("Individualized Treatment Effect") +
  ylab("Density") +
  scale_color_manual(name = "Group", 
                     labels = c("Y" = "Treatment", "N" = "Control"), 
                     values = c("orange", "#36648B")) +
  scale_fill_manual(name = "Group",
                    labels = c("Y" = "Treatment", "N" = "Control"), 
                    values = c("orange", "#36648B")) +
  theme_minimal()+
  theme(
    legend.position.inside = c(1, 1),
    legend.justification = c("right", "top"),
    legend.box.just = "right",
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),    # Removes plot background (outside the plot)
    text = element_text(size = 14),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )
  
  return(result)
}





## ---- ATE-ITE Visualization by groups for derivation and validation data ----------
plot_ATE_ITE_in_group <- function(dev.data = data.dev.rs, val.data = data.val.rs, log.odds = T, ylb=0, yub=2){
  data <- rbind(dev.data %>% mutate(sample = "derivation"), val.data %>%  mutate(sample = "validation"))
  result <- ggplot(data, aes(x = ITE.Group, y = ATE.odds)) +
    geom_line(aes(group = sample, color = sample), linewidth = 1, 
              position = position_dodge(width = 0.2)) +
    geom_point(aes(color = sample), size = 1.5, 
               position = position_dodge(width = 0.2)) +
    geom_errorbar(aes(ymin = ATE.lb, ymax = ATE.ub, color = sample), width = 0.2,
                  position = position_dodge(width = 0.2))+
    geom_hline(yintercept = ifelse(log.odds, 0, 1), linetype = "dashed", color = "black") +
    scale_color_manual(name = "Group",
                       labels = c("derivation" = "Training Data", "validation" = "Test Data"),
                       values = c("orange", "#36648B"))+
    scale_x_discrete(guide = guide_axis(n.dodge = 2))+
    ylim(ylb,yub)+
    xlab("ITE Group")+
    ylab(ifelse(log.odds, "ATE in Log Odds Ratio", "ATE in Odds Ratio"))+
    theme_minimal()+
    theme(
      legend.position.inside = c(0.9, 0.9),
      legend.justification = c("right", "top"),
      legend.box.just = "right",
      panel.grid.major = element_blank(),  # Removes major grid lines
      panel.grid.minor = element_blank(),  # Removes minor grid lines
      panel.background = element_blank(),  # Removes panel background
      plot.background = element_blank(),
      text = element_text(size = 14),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black")
    )

  return(result)
}

# visualization for quasi-poisson methods
plot_ATE_ITE_in_group_qp <- function(dev.data = data.dev.rs, val.data = data.val.rs, ylb = 0, yub = 2){
  data <- rbind(dev.data %>% mutate(sample = "derivation"), val.data %>%  mutate(sample = "validation"))
  result <- ggplot(data, aes(x = ITE.Group, y = ATE.odds)) +
    geom_line(aes(group = sample, color = sample), linewidth = 1, 
              position = position_dodge(width = 0.2)) +
    geom_point(aes(color = sample), size = 1.5, 
               position = position_dodge(width = 0.2)) +
    geom_errorbar(aes(ymin = ATE.lb, ymax = ATE.ub, color = sample), width = 0.2,
                  position = position_dodge(width = 0.2))+
    geom_hline(yintercept = 1, linetype = "dashed", color = "black") +
    scale_color_manual(name = "Group",
                       labels = c("derivation" = "Training Data", "validation" = "Test Data"),
                       values = c("orange", "#36648B"))+
    scale_x_discrete(guide = guide_axis(n.dodge = 2))+
    ylim(ylb,yub)+
    xlab("ITE Group")+
    ylab("ATE in Risk Ratio")+
    theme_minimal()+
    theme(
      legend.position.inside = c(0.9, 0.9),
      legend.justification = c("right", "top"),
      legend.box.just = "right",
      panel.grid.major = element_blank(),  # Removes major grid lines
      panel.grid.minor = element_blank(),  # Removes minor grid lines
      panel.background = element_blank(),  # Removes panel background
      plot.background = element_blank(),
      text = element_text(size = 14),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black")
    )
  
  return(result)
}




## ---- HTE repeated evaluation --------
repeated_plot_2 <- function(bh.est){
  result <- bh.est %>% 
  ggplot() +
  geom_density(aes(x = coef, color =RS, fill = RS), alpha = 0.5, linewidth=1) +
  facet_wrap(~sample, labeller = labeller(sample=c(`derivation` = "Training Data", `validation` = "Test Data"))) +
  xlab("ATE in Log Odds Ratio") +
  ylab("Density") +
  scale_color_manual(name = "Group", 
                     labels = c("benefit" = "Benefit", "harm" = "Harm"), 
                     values = c("orange", "#36648B")) +
  scale_fill_manual(name = "Group", 
                    labels = c("benefit" = "Benefit", "harm" = "Harm"), 
                    values = c("orange", "#36648B")) +
  theme_minimal()+
  theme(
    legend.position.inside = c(0.9, 0.9),
    legend.justification = c("right", "top"),
    legend.box.just = "right",
    panel.grid.major = element_blank(),  # Removes major grid lines
    panel.grid.minor = element_blank(),  # Removes minor grid lines
    panel.background = element_blank(),  # Removes panel background
    plot.background = element_blank(),
    text = element_text(size = 14),
    strip.text = element_text(size = 15),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )
return(result)
}


