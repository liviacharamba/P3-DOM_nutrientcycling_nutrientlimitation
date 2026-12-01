# Tests: 
#   Shapiro-Wilk for normality, 
#   Breusch-Pagan for homoscedasticity,
#   Harvey-Collier for linearity, 
#   Durbin-Watson for independence.
#
# p < 0.05 = assumption is violated.


library(readxl)
library(lmtest)


###########################################################################
# NITRATE - SUMMER 
###########################################################################

# NDB2 Summer
ndb2_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "NDB2")
model_ndb2_sum <- lm(DON ~ NO3_mgL, data = ndb2_sum)   
summary(model_ndb2_sum)                                

shapiro.test(residuals(model_ndb2_sum))  
bptest(model_ndb2_sum)                   
harvtest(model_ndb2_sum)                 
dwtest(model_ndb2_sum)                   

# KB1 Summer 
kb1_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "KB1")
model_kb1_sum <- lm(DON ~ NO3_mgL, data = kb1_sum)
summary(model_kb1_sum)

shapiro.test(residuals(model_kb1_sum))
bptest(model_kb1_sum)
harvtest(model_kb1_sum)
dwtest(model_kb1_sum)

# LYS Summer
lys_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "LYS")
model_lys_sum <- lm(DON ~ NO3_mgL, data = lys_sum)
summary(model_lys_sum)

shapiro.test(residuals(model_lys_sum))
bptest(model_lys_sum)
harvtest(model_lys_sum)
dwtest(model_lys_sum)

# CEP Summer
cep_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "CEP")
model_cep_sum <- lm(DON ~ NO3_mgL, data = cep_sum)
summary(model_cep_sum)

shapiro.test(residuals(model_cep_sum))
bptest(model_cep_sum)
harvtest(model_cep_sum)
dwtest(model_cep_sum)

# PLB Summer
plb_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "PLB")
model_plb_sum <- lm(DON ~ NO3_mgL, data = plb_sum)
summary(model_plb_sum)

shapiro.test(residuals(model_plb_sum))
bptest(model_plb_sum)
harvtest(model_plb_sum)
dwtest(model_plb_sum)

# NAZ Summer
naz_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Summer.xlsx", sheet = "NAZ")
model_naz_sum <- lm(DON ~ NO3_mgL, data = naz_sum)
summary(model_naz_sum)

shapiro.test(residuals(model_naz_sum))
bptest(model_naz_sum)
harvtest(model_naz_sum)
dwtest(model_naz_sum)


###########################################################################
# NITRATE - SPRING
###########################################################################

# NDB2 Spring
ndb2_spr <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Spring.xlsx", sheet = "NDB2")
model_ndb2_spr <- lm(DON ~ NO3_mgL, data = ndb2_spr)
summary(model_ndb2_spr)

shapiro.test(residuals(model_ndb2_spr))
bptest(model_ndb2_spr)
harvtest(model_ndb2_spr)
dwtest(model_ndb2_spr)

# LYS Spring
lys_spr <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.4- Correlation_Nitrate_Spring.xlsx", sheet = "LYS")
model_lys_spr <- lm(DON ~ NO3_mgL, data = lys_spr)
summary(model_lys_spr)

shapiro.test(residuals(model_lys_spr))
bptest(model_lys_spr)
harvtest(model_lys_spr)
dwtest(model_lys_spr)


###########################################################################
# PHOSPHATE - SUMMER
###########################################################################

# NDB2 Summer
p_ndb2_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "NDB2")
model_p_ndb2_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_ndb2_sum)
summary(model_p_ndb2_sum)

shapiro.test(residuals(model_p_ndb2_sum))
bptest(model_p_ndb2_sum)
harvtest(model_p_ndb2_sum)
dwtest(model_p_ndb2_sum)

# KB1 Summer
p_kb1_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "KB1")
model_p_kb1_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_kb1_sum)
summary(model_p_kb1_sum)

shapiro.test(residuals(model_p_kb1_sum))
bptest(model_p_kb1_sum)
harvtest(model_p_kb1_sum)
dwtest(model_p_kb1_sum)

# CEP Summer
p_cep_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "CEP")
model_p_cep_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_cep_sum)
summary(model_p_cep_sum)

shapiro.test(residuals(model_p_cep_sum))
bptest(model_p_cep_sum)
harvtest(model_p_cep_sum)
dwtest(model_p_cep_sum)

# LYS Summer
p_lys_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "LYS")
model_p_lys_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_lys_sum)
summary(model_p_lys_sum)

shapiro.test(residuals(model_p_lys_sum))
bptest(model_p_lys_sum)
harvtest(model_p_lys_sum)
dwtest(model_p_lys_sum)

# PLB Summer
p_plb_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "PLB")
model_p_plb_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_plb_sum)
summary(model_p_plb_sum)

shapiro.test(residuals(model_p_plb_sum))
bptest(model_p_plb_sum)
harvtest(model_p_plb_sum)
dwtest(model_p_plb_sum)

# NAZ Summer
p_naz_sum <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Summer.xlsx", sheet = "NAZ")
model_p_naz_sum <- lm(DOP_ugPL ~ P_ugPL, data = p_naz_sum)
summary(model_p_naz_sum)

shapiro.test(residuals(model_p_naz_sum))
bptest(model_p_naz_sum)
harvtest(model_p_naz_sum)
dwtest(model_p_naz_sum)


###########################################################################
# PHOSPHATE - SPRING  
###########################################################################

# NDB2 Spring
p_ndb2_spr <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Spring.xlsx", sheet = "NDB2")
model_p_ndb2_spr <- lm(DOP_ugPL ~ P_ugPL, data = p_ndb2_spr)
summary(model_p_ndb2_spr)

shapiro.test(residuals(model_p_ndb2_spr))
bptest(model_p_ndb2_spr)
harvtest(model_p_ndb2_spr)
dwtest(model_p_ndb2_spr)

# KB1 Spring
p_kb1_spr <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Spring.xlsx", sheet = "KB1")
model_p_kb1_spr <- lm(DOP_ugPL ~ P_ugPL, data = p_kb1_spr)
summary(model_p_kb1_spr)

shapiro.test(residuals(model_p_kb1_spr))
bptest(model_p_kb1_spr)
harvtest(model_p_kb1_spr)
dwtest(model_p_kb1_spr)

# CEP Spring
p_cep_spr <- read_excel("Z:/Projects/GACR-DFG/Paper/3/Resubmission/Statistics/Addition Experiments/Fig.3- Correlation_Phosphate_Spring.xlsx", sheet = "CEP")
model_p_cep_spr <- lm(DOP_ugPL ~ P_ugPL, data = p_cep_spr)
summary(model_p_cep_spr)

shapiro.test(residuals(model_p_cep_spr))
bptest(model_p_cep_spr)
harvtest(model_p_cep_spr)
dwtest(model_p_cep_spr)
