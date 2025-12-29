install.packages("ggtern")
library(ggtern)
library(tidyverse)
library(ggrepel)
set.seed(629)
n <- 50
df <- data.frame(
  Growth = runif(n),
  Survival = runif(n),
  Respiration = runif(n)
)

#Normalize rows so they sum to 1
df <- df %>%
  mutate(
  total = Growth + Survival + Respiration,
  Growth = Growth / total,
  Survival = Survival / total,
  Respiration = Respiration / total
) %>%
  select(-total)

#define shaded regions 
region_polys <- bind_rows(
  #growth-dominated region near top vertex
  data.frame(
    Growth = c(1,0.6,0.6),
    Survival = c(0.0,0.4,0.0),
    Respiration = c(0.0,0.0,0.4),
    Region = "Growth-dominated"
  ),
  #non-growth-dominated region near left vertex
  data.frame(
    Growth = c(0.0,0.4,0.0),
    Survival = c(1.0,0.6,0.6),
    Respiration = c(0.0,0.0,0.4),
    Region = "Non-growth dominated"
  ),
  #respiration-dominated region near right vertex
  data.frame(
    Growth = c(0.0,0.4,0.0),
    Survival = c(0.0,0.0,0.4),
    Respiration = c(1.0,0.6,0.6),
    Region = "Respiration-dominated"
  )
)

ex_points <- data.frame(
  Growth = c(0.2,0.6,0.2),
  Respiration = c(0.2,0.2,0.7),
  Survival = c(0.6,0.2,0.1)
)

ex_points$label <- c("1","2","3")

p <- ggtern(df,aes(x=Growth, y=Survival, z=Respiration))+
  #shaded interpretation regions
  geom_polygon(
    data = region_polys,
    aes(fill = Region),
    alpha=0.12, color=NA
  )+
  #all points
  # geom_point(alpha=0.7, size=3)+
  #hightlighted labeled points
  geom_point(data=ex_points,  
             size=3, color="purple",alpha=0.5)+
  geom_text(data=ex_points,aes(label=label),
            vjust=-0.8,size=4, position = position_identity())+
  # geom_text_repel(data=ex_points, aes(label = label),size=3, show.legend = F)+
  # #Arrow toward higher Growth
  # geom_segment(data=arrow_df,
  #              aes(x=x,y=y,z=z,xend=xend,yend=yend,zend=zend),
  #              arrow = arrow(length = unit(0.02,"npc")),
  #              linewidth = 0.4)+
  # geom_text(data = arrow_df,
  #           aes(x=xend, y=yend, z=zend, label=label),vjust=-0.5,size=3)+
  theme_bw()+
  theme_showarrows()+
  labs(title="Ternary Plot of Microbial Carbon Allocation")+
  Tlab("Non-growth (Survival Anabolism)")+
  Llab("Growth")+
  Rlab("Respiration")+
  theme(plot.background = element_blank(),
        legend.position = "bottom",
        legend.margin = margin(t=-10),
        tern.axis.title =element_text(size = 12),
        tern.axis.title.R =element_text(hjust=1,vjust = 2.2),
        tern.axis.title.L =element_text(hjust=-0.1,vjust = 2.2),
        plot.title = element_text(face = "bold",hjust = 0.5, margin=margin(b=-10)))
print(p)
ggsave("Plot_MCA.tiff",width = 10,height = 5, dpi = 300 )
