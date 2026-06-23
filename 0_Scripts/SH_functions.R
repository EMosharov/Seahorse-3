
# Function to plot plate layout
SH_plate_layout_plot <- function(df, color_by, col_map){
  if(color_by == "Group"){
    scale_color <- scale_color_manual(values = col_map)
  }else{
    scale_color <- scale_color_manual(name = "Outliers", 
                                      values = c("black", "red"), 
                                      labels = c("keep", "exclude"))
  }

  p <- ggplot(data = df)+
        aes(y = Row, x = Col, color=.data[[color_by]]) +
        geom_point(size = 8)   +
        theme_bw() +
        labs(x=NULL, y = NULL)
    
  return(p + scale_color)
}

# Function to plot individual traces
SH_kinetics_facet_plot <- function(df, ordinate, grouped=TRUE, color_by, col_map){
  if(color_by == "Group"){
    scale_color <- scale_color_manual(values = col_map)
  }else{
    scale_color <- scale_color_manual(values = c("black", "red"))
  }
  
    Facet_Type  <-  if_else(grouped==TRUE, "~Group", "Group~Well")

  p <- ggplot(data = df)+
    aes(x = Time, y = .data[[ordinate]], color=.data[[color_by]], group=Well) +
    geom_line(linewidth=0.5, show.legend=FALSE)+
    geom_point(size=1, show.legend=FALSE)+
    # scale_color_manual(values = (col_map[2:Group_N])) +
    facet_wrap(as.formula(Facet_Type))+
    theme_bw()+
    labs(y=ordinate)
  return(p + scale_color)
}