data(SaratogaHouses,package="mosaicData")
df<-dplyr::select_if(SaratogaHouses, is.numeric)
r<-cor(df, use="complete.obs")
round(r,2)
library(ggplot2)
library(ggcorrplot)
ggcorrplot(r,
           hc.order=TRUE,
           type = "lower",
           lab=TRUE)
data(SaratogaHouses, package="mosaicData")
houses_lm<-lm(price ~ lotSize+ age + landValue +
                livingArea +  bedrooms +  bathrooms+
                waterfront,
              data= SaratogaHouses)
library(ggplot2)
library(visreg)
visreg(houses_lm,"livingArea",gg=TRUE)+
  scale_y_continuous(label=scales::dollar)+
  labs(title="Relationship between price and location",
       subtitle=paste0("controlling for lot size,age,",
                       "land value, bedrooms and bathrooms"),
       caption="source: Sartoga Housing Data (2006)",
       y="Home Price",
       x="Waterfront")
data(CPS85, package="mosaicData")
cps85_glm<-glm(married ~ sex + age + sex*age + race + sector,
               family="binomial",
               data=CPS85)
library(ggplot2)
library(visreg)
visreg(cps85_glm,"age",
       gg=TRUE,
       scale="response")+
  labs(y="prob(Married)",
       x="Age",
       title="Relationship of age and marital status",
       subtitle="controlling for sex, race, and job sector",
       caption = "source:Current Population Survey 1985")