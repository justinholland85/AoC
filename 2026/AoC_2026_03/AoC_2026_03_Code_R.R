######################################################################################################
#/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\#
# AoC Header 
#\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/#
######################################################################################################

source("C:/Users/justi/OneDrive/Documents/GitHub/RLibrary/Start.R")

Root          <-  "C:/Users/justi/OneDrive/Documents/GitHub/AoC/"
Year          <-  2026
Day           <-  3

Ref           <-  paste0("AoC_", Year, "_", Lib.LeadingZeros(Day, 2))
Dir           <-  paste0(Root,Year,"/", Ref)


# Name.Data.0a      <-  paste0(Ref, "_Input_0a.txt")
# Name.Data.0b      <-  paste0(Ref, "_Input_0b.txt")

Name.Data.0a_7    <-  paste0(Ref, "_Input_0a_7.txt")
Name.Data.0a_9    <-  paste0(Ref, "_Input_0a_9.txt")
Name.Data.0a_10   <-  paste0(Ref, "_Input_0a_10.txt")
Name.Data.0b_3    <-  paste0(Ref, "_Input_0b_3.txt")
Name.Data.0b_6    <-  paste0(Ref, "_Input_0b_6.txt")
Name.Data.0       <-  paste0(Ref, "_Input_0.txt")
Name.Data.1       <-  paste0(Ref, "_Input_1.txt")

#====================================================================================================#
# Data  
#====================================================================================================#

setwd(Dir)
# Data.0a     <-  readLines(Name.Data.0a)
# Data.0b     <-  readLines(Name.Data.0b)
Data.0      <-  readLines(Name.Data.0)
Data.0a_7   <-  readLines(Name.Data.0a_7)
Data.0a_9   <-  readLines(Name.Data.0a_9)
Data.0a_10  <-  readLines(Name.Data.0a_10)
Data.0b_3   <-  readLines(Name.Data.0b_3)
Data.0b_6   <-  readLines(Name.Data.0b_6)
Data.1      <-  readLines(Name.Data.1)


######################################################################################################
#/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\#
# Part.1
#\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/#
######################################################################################################
# Data   <-  Data.0
# Data   <-  Data.0a_7  
# Data   <-  Data.0a_9  
# Data   <-  Data.0a_10  

# Data   <-  Data.1

F.Part.1          <-  function(Data){

  Map             <-  do.call(rbind, strsplit(Data, "")) == "#"
  
  Nx              <-  nrow(Map)
  Ny              <-  ncol(Map)
  
  Grid            <-  Lib.Gridify(X = seq(Nx),
                                  Y = seq(Ny))
  
  Trees           <-  data.table("X" = c(Grid$Mat.X), 
                                 "Y" = c(Grid$Mat.Y))[c(Map), ]
  
  Trees$ID        <-  seq(1, nrow(Trees))
  
  # [ID.a < ID.b,] removes duplicates and self references
  
  Pairs.X         <-  data.frame(merge(Trees, Trees, by = "X", allow.cartesian = TRUE, suffixes = c(".a", ".b"))[ID.a < ID.b,])
  Pairs.X$Delta   <-  Pairs.X$Y.b - Pairs.X$Y.a
  
  Pairs.X$X.cd    <-  Pairs.X$X + Pairs.X$Delta  
  
  Match.c         <-  Lib.Tuple.Match(data.frame(Pairs.X$X.cd, Pairs.X$Y.a), 
                                      data.frame(Trees$X, Trees$Y))
  
  Match.d         <-  Lib.Tuple.Match(data.frame(Pairs.X$X.cd, Pairs.X$Y.b), 
                                      data.frame(Trees$X, Trees$Y))
  
  Pairs.X$ID.c    <-  Match.c
  Pairs.X$ID.d    <-  Match.d
  
  Quads           <-  Pairs.X[!is.na(Pairs.X$ID.c) & !is.na(Pairs.X$ID.d), ]

  Squares         <-  nrow(Quads)
  
  return(Squares)
  
}  


#====================================================================================================#
# Execute
#====================================================================================================#

F.Part.1(Data.0a_10)
F.Part.1(Data.1)




######################################################################################################
#/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\#
# Part.2
#\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/#
######################################################################################################
# Data   <-  Data.0
# Data   <-  Data.0b_3
# Data   <-  Data.0b_6  
# Data   <-  Data.1

F.Part.2                   <-  function(Data){
  
  
  Map             <-  do.call(rbind, strsplit(Data, "")) == "#"
  
  Nx              <-  nrow(Map)
  Ny              <-  ncol(Map)
  
  Grid            <-  Lib.Gridify(X = seq(Nx),
                                  Y = seq(Ny))
  
  Trees           <-  data.frame("X" = c(Grid$Mat.X), 
                                 "Y" = c(Grid$Mat.Y))[c(Map), ]
  
  Trees$ID        <-  seq(1, nrow(Trees))
  
  #--------------------------------------------------------------------------------------------------#
  # Tree check
  #--------------------------------------------------------------------------------------------------#
  
  ID    <-  4
  
  F.TreeCheck    <- function(ID){
    
    X                        <-  Trees$X[ID] 
    Y                        <-  Trees$Y[ID]
    
    Remainder                <-  Trees[Trees$ID > ID, ]
    names(Remainder)[1:3]    <-  c("X.b", "Y.b", "ID.b")
    
    Remainder$dX             <-  Remainder$X.b - X
    Remainder$dY             <-  Remainder$Y.b - Y
    
    Remainder$X.c            <-  Remainder$X.b - Remainder$dY 
    Remainder$Y.c            <-  Remainder$Y.b + Remainder$dX
    
    Remainder$X.d            <-  Remainder$X.c - Remainder$dX 
    Remainder$Y.d            <-  Remainder$Y.c - Remainder$dY
    
    Remainder$ID.c           <-  Remainder$ID.b[Lib.Tuple.Match(data.frame(Remainder$X.c, Remainder$Y.c), 
                                                                data.frame(Remainder$X.b, Remainder$Y.b))]          
    
    Remainder$ID.d           <-  Remainder$ID.b[Lib.Tuple.Match(data.frame(Remainder$X.d, Remainder$Y.d), 
                                                                data.frame(Remainder$X.b, Remainder$Y.b))]          
    
    Squares                  <-  Remainder[which(!is.na(Remainder$ID.c) & !is.na(Remainder$ID.d)), ]        
    
    return(nrow(Squares))
    
  } 
  
  #--------------------------------------------------------------------------------------------------#
  # Loop
  #--------------------------------------------------------------------------------------------------#
  
  Squares  <-  numeric(0)
  
  for(i in 1:(nrow(Trees)-1)){
    
    Squares[[i]]  <- F.TreeCheck(i)
    
  }
  
  return(sum(Squares))
  
}  


#====================================================================================================#
# Execute
#====================================================================================================#

F.Part.2(Data.0b_6)
F.Part.2(Data.1)

