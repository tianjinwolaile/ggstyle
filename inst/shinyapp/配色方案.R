# devtools::install_github("sz-zyp/ggstyle")
library(tidyverse)
library(ggstyle)


df = read.delim("inst/shinyapp/@colors.txt",header = F) %>%
  tibble() %>%
  set_names(c("colorStr")) %>%
  mutate(colorList = str_split(colorStr,",")) %>%
  mutate(n = lengths(colorList)) %>%
  filter(n > 5 ) %>%
  arrange(n) %>%
  mutate(id = paste0("color",row_number())) %>%
  mutate(colorList2 = map(colorList, ~ ggstyle::palette2color(.x, n = 8, modeColor = "auto"))) %>%
  select(id,colorStr,colorList2)



colorList=setNames(df$colorList2, df$id)

# 画图

# 画颜色板

map2(colorList,names(colorList),function(color,name){
  # color = colorList[[1]]
  # name = names(colorList)[[1]]

  dfPlot = data.frame(
    x = (1:length(color)),
    y=2,
    value = color
  ) %>%
    rowwise() %>%
    mutate(rgb=col2rgb(value) %>% unlist() %>% paste0(collapse = ",")) %>%
    ungroup()

  p = ggplot(dfPlot,aes(x=x,y=y,fill=value,color=value))+
    geom_point(size=24)+
    xlim(0,9)+
    ylim(0.5,3)+
    geom_text(aes(y=0.85,label=rgb),color="black",size=3,check_overlap = F)+
    geom_text(aes(y=1.2,label=value),color="black",size=3.5,check_overlap = F)+
    theme_void()+
    theme(legend.position  = "none")+
    scale_color_sci(palette = color, type = "discrete", modeColor = "auto")
  p

  ggsave(p, filename = paste0("inst/shinyapp/figs/",name,".png"), width = 8, height = 2, dpi = 300)


})



























