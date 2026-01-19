require(tidymodels) #Modelos de machine learning
require(brulee) 
require(terra) #Datos tipo raster
require(sf) #Datos tipo vector

#Definir area de interes
#bbox:xmin,ymin,xmax,ymax
lim<-st_bbox(c(xmin = 4766918,ymin = 2655332,
          xmax = 4771247, ymax = 2659486),crs = "epsg:9377") |> 
 st_as_sfc()



#Leer imagen satelital
img<-rast("composite.tif"  )
#Graficar la imagen satelital
plotRGB(img,r = 4,g = 2, b = 1,stretch = "lin")

#Resolución espectral de la imagen
#Número de bandas
nlyr(img)

#Nombres de la imagen satelital
names(img) <-c("B","G","R","NIR")

#Transformar coordenadas a 
#origen único
img<-project(x = img,y = "epsg:9377")

#Cortamos la imaglim#Cortamos la imagen con el limite de
#santuario
img_crop<-crop(x = img,lim) |> 
 mask(vect(lim))

plotRGB(img_crop,stretch = "lin")

#Altura del dosel

#Tolan, J.et al 2024
#'Very high resolution canopy height maps from RGB imagery using 
#self-supervised vision transformer and convolutional decoder trained on aerial
#lidar'

#Repositorio: Google engine
#ee.ImageCollection("projects/sat-io/open-datasets/facebook/meta-canopy-height");

chm<-rast("chm_model_Colorados.tif") |> 
 project("epsg:9377") |> 
 resample(img_crop)

vars<-c(img_crop,chm)

#Raster a data frame
df_cov <-as.data.frame(vars,xy = T) 

df_cov<-df_cov[complete.cases(df_cov),]

setwd("~/Library/CloudStorage/GoogleDrive-ahsilvad@unal.edu.co/My Drive/Parques_nacionales/Colorados/CS_Colorados")
list.files()
#Leer el shafile con puntos de entrenamiento
sp<-read_sf("Puntos_entrenamiento2025.shp") |> 
 st_transform(crs = "epsg:9377")
unique(sp$Clase)



tapply(sp$Clase,sp$Clase,length)
plot(sp$geometry,add = T)
sp$id<-1:nrow(sp)


#Extraer la informacion de la imagen satelital
#A partir de los puntos de entrenamiento
df_matrix<-terra::extract(vars,sp)

df_model<-inner_join(sp |> st_drop_geometry(),
                     df_matrix,by = c("id" = "ID"))

df_model$Clase<-as.factor(df_model$Clase)

#Modelacion: Modelo supervisado/clasificado

df_model<-df_model[complete.cases(df_model),]

#Separar los puntos de entrenamiento y validación
df_split <- initial_split(df_model, strata = Clase)

df_train <- training(df_split) #Puntos de entrenamiento: ajuste del modelo
df_test <- testing(df_split)# Metricas de validación


#Configuración del modelo
model_rec <- 
 recipe(Clase ~ B + G + R + NIR+cover_code,
        data = df_train) |> 
 step_normalize(all_predictors())


#Elegir el tipo de modelo/algoritmo
#Modelo random Forest
rf_spec<-rand_forest(mode = "classification", 
                     mtry = 2, trees = 80) %>%
 set_engine("randomForest")

#Flujo de trabajo
rf_wflow <- 
 model_rec %>% workflow(rf_spec)

#Semillas
set.seed(987)
#Ajuste del modelo
nnet_fit <- fit(rf_wflow, df_train)
nnet_fit %>% extract_fit_engine()

#Metricas de validación
val_results <- 
 df_test |> 
 bind_cols(
  predict(nnet_fit, new_data = df_test),
  predict(nnet_fit, new_data = df_test, type = "prob"))


#Accuracy
val_results %>% accuracy(truth = Clase, .pred_class)
val_results %>% conf_mat(truth = Clase, .pred_class)

#Aplicar el modelo sobre los datos de la imagen
p <- predict(nnet_fit, new_data = df_cov)

#Convertir a numeros
df_cov$class<-as.numeric(p$.pred_class)

#Reconstruir raster
r<-rast(df_cov,crs = "epsg:9377", type = "xyz")

plot(r$class,col = c("darkgreen","yellow","olivedrab"))


#Area (ha) por coberturas
expanse(r$class,unit = "ha",byValue = T)

writeRaster(r$class,filename = "ModeloCobertura.tif",overwrite = T,
            filetype = "GTiff")

