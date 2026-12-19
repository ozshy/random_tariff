# random_tariff_2026_mm_dd.R 
# Simulations (verification) of computations in a paper titled: "Random Tariff Wards."

# packages used
library(ggplot2); theme_set(theme_bw())
library(latex2exp)# LaTeX in ggplot
#library(xtable)# export data frames to LaTeX tables

#Start Figure 1: Business uncertainty survey####

(industry_index.vec = c("A", "B", "C", "D", "E"))
(industry.vec = c("Construction, Real Estate, Mining, Utilities", "Manufacturing", "Retail and Wholesale Trade", "Business Services", "Other Services"))
#
(percentage.vec = round(c(68.5, 86.5, 85.4, 56.1, 60.9)))
#
(sbu.df = data.frame(industry.vec, industry_index.vec, percentage.vec))
#
ggplot(sbu.df, aes(x = reorder(industry_index.vec, percentage.vec), y = percentage.vec)) +
  geom_col(fill="cyan")+ coord_flip() +
  geom_text(aes(label = paste0(percentage.vec, "%")), 
            vjust = 0, hjust = -0.05,
            color = "black",
            size = 6)  +
  geom_text(aes(label = industry.vec), 
            vjust = 0, hjust = 1.5,
            color = "black",
            size = 6) +labs(x="Sector",
                            y = "Percentage answering: YES")  +theme(axis.text.x = element_text(size = 14, color = "black"), axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +scale_y_continuous(breaks = seq(0, 100, 10),  labels = function(y) scales::percent(y / 100)) + theme(axis.text.y = element_blank())

#End Figure 1: Business uncertainty survey####

# Model parameters ####
(alpha = 120)# demand
(beta = 2)
(gamma = 1)
(rho1 = 0.5)
(rho2 = 0.9)
#
(c = 60)# unit production cost
#
#(T = 40)# tariff (specific) => reduce T to obtain lower lambda_hat => improved visualization of the minimum
(T = 44)# tariff (specific) 

# Defining the tariff war probability 
(lambda.vec = seq(0,1,0.005))

#Start Section 4 and Figure 3 (profits)####

# Verify Assumption 4 ensuring xf = yh > 0 (export levels)
(T_bar = (alpha-c)*(2*beta -gamma)/(2*beta))
T < T_bar

## rho1 begins
# Equation (4) (5): equilibrium sales of X and Y [rho1]
(xh.vec = ((alpha-c)*(2*beta-gamma) +T*gamma*lambda.vec)/(4*beta^2-gamma^2))
#
(xf.vec = ((alpha-c)*(2*beta-gamma) -2*T*beta*lambda.vec*rho1)/(4*beta^2-gamma^2))
#
(yf.vec = ((alpha-c)*(2*beta-gamma) +T*gamma*lambda.vec*rho1)/(4*beta^2-gamma^2))
#
(yh.vec = ((alpha-c)*(2*beta-gamma) -2*T*beta*lambda.vec)/(4*beta^2-gamma^2))

# Equations (6) and (7): eql prices [rho1]
(pxh.vec = (T*beta*gamma*lambda.vec +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))
#
(pxf.vec = (T*lambda.vec*rho1*(2*beta^2-gamma^2) +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))
#
(pyf.vec = (T*beta*lambda.vec*gamma*rho1 +(2*beta-gamma) *(c*(beta+gamma) +alpha*beta))/(4*beta^2-gamma^2))
#
(pyh.vec = (T*lambda.vec*(2*beta^2-gamma^2) +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))

# Equations (9): Expected sellers' export prices. Verify > 0. [rho1]
(sxf.vec = pxf.vec -lambda.vec*rho1*T)
(syh.vec = pyh.vec -lambda.vec*T)

# expected profits: equations (2) (3) yielding (10) and (11) [rho1]
(profitx.vec = (pxh.vec-c)*xh.vec +lambda.vec*rho1*(pxf.vec-c-T)*xf.vec +(1-lambda.vec*rho1)*(pxf.vec-c)*xf.vec)# from (2)
#
(profitx.vec = beta*(T^2*lambda.vec^2*(4*beta^2*rho1^2 +gamma^2) -2*T*lambda.vec*(alpha-c)*(2*beta-gamma)*(2*beta*rho1-gamma) +2*(alpha-c)^2 *(2*beta-gamma)^2)/(4*beta^2-gamma^2)^2)# directly from (8), should equal (2)
#
(profity.vec = (pyf.vec-c)*yf.vec +lambda.vec*(pyh.vec-c-T)*yh.vec +(1-lambda.vec)*(pyh.vec-c)*yh.vec)# from (3)
#
(profity.vec = beta*(T^2*lambda.vec^2*(4*beta^2 +gamma^2*rho1^2) -2*T*lambda.vec*(alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho1) +2*(alpha-c)^2 *(2*beta-gamma)^2)/(4*beta^2-gamma^2)^2)# directly from (9), should equal (3)

# eq (12): lambda hat X and Y [rho1]
# compare with lambda minimizes profitx 
(lambda_hat_x=lambda.vec[which.min(profitx.vec)]) 
(lambda_hat_x = (alpha-c)*(2*beta-gamma)*(2*beta*rho1-gamma)/(T*(4*beta^2*rho1^2 +gamma^2)))
#
(lambda_hat_y=lambda.vec[which.min(profity.vec)])
(lambda_hat_y = (alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho1)/(T*(4*beta^2 +gamma^2*rho1^2)))
# lambda x is larger than lambda y
lambda_hat_x > lambda_hat_y
lambda_hat_x - lambda_hat_y

# Verify T is above Tx and Ty in eq (13) [rho1]
(Tx = (alpha-c)*(2*beta-gamma)*(2*beta*rho1-gamma)/(4*beta^2*rho1^2+gamma^2))
T > Tx
#
(Ty = (alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho1)/(4*beta^2+gamma^2*rho1^2))
T > Tx

## rho2 begins
# Equation (4) (5): equilibrium sales of X and Y [rho2]
(xh2.vec = ((alpha-c)*(2*beta-gamma) +T*gamma*lambda.vec)/(4*beta^2-gamma^2))
#
(xf2.vec = ((alpha-c)*(2*beta-gamma) -2*T*beta*lambda.vec*rho2)/(4*beta^2-gamma^2))
#
(yf2.vec = ((alpha-c)*(2*beta-gamma) +T*gamma*lambda.vec*rho2)/(4*beta^2-gamma^2))
#
(yh2.vec = ((alpha-c)*(2*beta-gamma) -2*T*beta*lambda.vec)/(4*beta^2-gamma^2))

# Equations (6) and (7): eql prices with rho2
(pxh2.vec = (T*beta*gamma*lambda.vec +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))
#
(pxf2.vec = (T*lambda.vec*rho2*(2*beta^2-gamma^2) +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))
#
(pyf2.vec = (T*beta*lambda.vec*gamma*rho2 +(2*beta-gamma) *(c*(beta+gamma) +alpha*beta))/(4*beta^2-gamma^2))
#
(pyh2.vec = (T*lambda.vec*(2*beta^2-gamma^2) +(2*beta-gamma)*(c*(beta+gamma)+alpha*beta))/(4*beta^2-gamma^2))

# Equations (9): Expected sellers' export prices. Verify > 0. [rho2]
(sxf2.vec = pxf2.vec -lambda.vec*rho2*T)
(syh2.vec = pyh2.vec -lambda.vec*T)

# expected profits: equations (2) (3) yielding (8) and (9) [rho2]
(profitx2.vec = (pxh2.vec-c)*xh2.vec +lambda.vec*rho2*(pxf2.vec-c-T)*xf2.vec +(1-lambda.vec*rho2)*(pxf2.vec-c)*xf2.vec)# from (2)
#
(profitx2.vec = beta*(T^2*lambda.vec^2*(4*beta^2*rho2^2 +gamma^2) -2*T*lambda.vec*(alpha-c)*(2*beta-gamma)*(2*beta*rho2-gamma) +2*(alpha-c)^2 *(2*beta-gamma)^2)/(4*beta^2-gamma^2)^2)# directly from (8), should equal (2)
#
(profity2.vec = (pyf2.vec-c)*yf2.vec +lambda.vec*(pyh2.vec-c-T)*yh2.vec +(1-lambda.vec)*(pyh2.vec-c)*yh2.vec)# from (3)
#
(profity2.vec = beta*(T^2*lambda.vec^2*(4*beta^2 +gamma^2*rho2^2) -2*T*lambda.vec*(alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho2) +2*(alpha-c)^2 *(2*beta-gamma)^2)/(4*beta^2-gamma^2)^2)# directly from (9), should equal (3)

# eq (12): lambda hat X and Y [rho2]
# compare with lambda minimizes profitx 
(lambda_hat_x2=lambda.vec[which.min(profitx2.vec)]) 
(lambda_hat_x2 = (alpha-c)*(2*beta-gamma)*(2*beta*rho2-gamma)/(T*(4*beta^2*rho2^2 +gamma^2)))
#
(lambda_hat_y2=lambda.vec[which.min(profity2.vec)])
(lambda_hat_y2 = (alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho2)/(T*(4*beta^2 +gamma^2*rho2^2)))
# lambda x is larger under rho2
lambda_hat_x2 > lambda_hat_y2
lambda_hat_x2 - lambda_hat_y2

# Verify T is above Tx and Ty in eq (13) [rho2]
(Tx2 = (alpha-c)*(2*beta-gamma)*(2*beta*rho2-gamma)/(4*beta^2*rho2^2+gamma^2))
T > Tx2
#
(Ty2 = (alpha-c)*(2*beta-gamma)*(2*beta-gamma*rho2)/(4*beta^2+gamma^2*rho2^2))
T > Tx2

# make it a data.frame
(profit.df = data.frame(lambda.vec, profitx.vec, profity.vec, profitx2.vec, profity2.vec))

ggplot(profit.df, aes(x=lambda.vec)) +geom_line(aes(y=profitx.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=profity.vec), linetype="solid", linewidth=1.2, color="blue") +geom_line(aes(y=profitx2.vec), linetype="longdash", linewidth=1.2, color="black") +geom_line(aes(y=profity2.vec), linetype="longdash", linewidth=1.2, color="blue") +geom_vline(xintercept = lambda_hat_x, color = "black", linewidth = 1.2) +annotate("text", x = lambda_hat_x+0.02, y = 540, label = TeX("$\\hat{\\lambda}^X$"), size = 8, color="black")+geom_vline(xintercept = lambda_hat_y, color = "blue", linewidth = 1.2) +annotate("text", x = lambda_hat_y+0.02, y = 550, label = TeX("$\\hat{\\lambda}^Y$"), size = 8, color="blue") + scale_x_continuous(breaks = seq(0,1,0.1)) + scale_y_continuous(breaks = seq(0,600,25)) +labs(x=TeX("Probability $\\lambda$ of an import tariff in country $H$"), y=TeX("Expected profits of firm $X$: $E \\pi^X$ and firm $Y$: $E \\pi^Y$")) +theme(axis.text.x = element_text(size = 14, color = "black"), axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +annotate("text", x = 0.38, y = 495, label = TeX("$E \\pi^X$ ($\\rho=0.9$)"), size = 8, color="black") +annotate("text", x = 0.65, y = 427, label = TeX("$E \\pi^Y$ ($\\rho=0.9$)"), size = 8, color="blue") +annotate("text", x = 0.38, y = 550, label = TeX("$E \\pi^X$ ($\\rho=0.5$)"), size = 8, color="black") +annotate("text", x = 0.65, y = 392, label = TeX("$E \\pi^Y$ ($\\rho=0.5$)"), size = 8, color="blue") +geom_segment(aes(x = 0.29, y = 540, xend = 0.29, yend = 492), arrow = arrow(length = unit(0.5, "cm")), colour = "black", linewidth = 1) +geom_segment(aes(x = 0.56, y = 390, xend = 0.56, yend = 420), arrow = arrow(length = unit(0.5, "cm")), colour = "blue", linewidth = 1) +geom_vline(xintercept = lambda_hat_y2, color = "blue", linewidth = 1.2, linetype = "longdash") +geom_vline(xintercept = lambda_hat_x2, color = "black", linewidth = 1.2, linetype = "longdash") +annotate("text", x = lambda_hat_x2+0.02, y = 540, label = TeX("$\\hat{\\lambda}^X$"), size = 8, color="black") +annotate("text", x = lambda_hat_y2-0.02, y = 550, label = TeX("$\\hat{\\lambda}^Y$"), size = 8, color="blue") +annotate("text", x=0, y=450, label="No import tariffs (free trade)", size=8, color="red", angle=90) +annotate("text", x=1.01, y=475, label=TeX("Import tariff in country H with probability $\\lambda =1$"), size=8, color="red", angle=90)

#info for the caption of Figure 3:
rho1
rho2
round(lambda_hat_x,2)# rho=0.5
round(lambda_hat_y,2)# rho=0.5
#
round(lambda_hat_x2,2)# rho=0.9
round(lambda_hat_y2,2)# rho=0.9
#
alpha
beta
gamma
c
T

#End Figure 3: Profits####

#Start Figure 2 unit sales####
# for rho=0.5
rho1
(xy.df = data.frame(lambda.vec, xh.vec, xf.vec, yf.vec, yh.vec))
# for rho=0.9
#(xy2.df = data.frame(lambda.vec, xh2.vec, xf2.vec, yf2.vec, yh2.vec))

ggplot(xy.df, aes(x=lambda.vec)) +geom_line(aes(y=xh.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=xf.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=yf.vec), linetype="longdash", linewidth=1.2, color="black") +geom_line(aes(y=yh.vec), linetype="longdash", linewidth=1.2, color="black") + scale_x_continuous(breaks = seq(0,1,0.1)) + scale_y_continuous(breaks = seq(0,15,1)) +labs(x=TeX("Probability $\\lambda$ of an import tariff in country $H$"), y=TeX("Unit sales: domestic: $x_H$, $y_F$ and exports: $x_F$, $y_H$")) +theme(axis.text.x = element_text(size = 14, color = "black"),  axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +geom_vline(xintercept = lambda_hat_y, color = "red", linewidth = 1.2, linetype = "longdash") +geom_vline(xintercept = lambda_hat_x, color = "red", linewidth = 1.2, linetype = "solid") +annotate("text", x = lambda_hat_x+0.02, y = 11, label = TeX("$\\hat{\\lambda}^X$"), size = 8, color="red") +annotate("text", x = lambda_hat_y+0.02, y = 11, label = TeX("$\\hat{\\lambda}^Y$"), size = 8, color="red") +annotate("text", x=0, y=7, label="No import tariffs (free trade)", size=8, color="red", angle=90) +annotate("text", x=1.01, y=7.5, label=TeX("Import tariff in country H with probability $\\lambda =1$"), size=8, color="red", angle=90) +annotate("text", x=0.4, y=10.5, label=TeX("$x_F$ (exports)"), size=8, color="black", angle=0) +annotate("text", x=0.4, y=6, label=TeX("$y_H$ (exports)"), size=8, color="black", angle=0) +annotate("text", x=0.7, y=12.1, label=TeX("$y_F$ (domestic)"), size=8, color="black", angle=0) +annotate("text", x=0.7, y=15, label=TeX("$x_H$ (domestic)"), size=8, color="black", angle=0)

#End Figure 2 unit sales####

#+++++++++++++++++++

#Begin: Figure 4: (certainty sales)####
# Certainty unit sales levels (section 6 in the paper, equations (18) & (19))

#free trade
(xf00 = (alpha-c)/(2*beta+gamma))
(xh00 = (alpha-c)/(2*beta+gamma))
(yf00 = (alpha-c)/(2*beta+gamma))
(yh00 = (alpha-c)/(2*beta+gamma))
# verify free trade prices > 0
(pxf00 = alpha -beta*xf00 -gamma*yf00)
(sxf00 = pxf00)# no tariff: sellers price = consumer price

# tariff war
(xfTT = ((alpha-c)*(2*beta-gamma) -2*T*beta)/(4*beta^2-gamma^2))
(xhTT = ((alpha-c)*(2*beta-gamma) +T*gamma)/(4*beta^2-gamma^2))
(yfTT = ((alpha-c)*(2*beta-gamma) +T*gamma)/(4*beta^2-gamma^2))
(yhTT = ((alpha-c)*(2*beta-gamma) -2*T*beta)/(4*beta^2-gamma^2))
# verify tariff war prices > 0
(pxfTT = alpha -beta*xfTT -gamma*yfTT)#consumer price export
(sxfTT = pxfTT -T)# seller price export
(pxhTT = alpha -beta*xhTT -gamma*yhTT)#consumer price domestic
(pyhTT = alpha -beta*yhTT -gamma*xhTT)#consumer price export
(syhTT = pyhTT -T)# seller price export
(pyfTT = alpha -beta*yfTT -gamma*xfTT)#consumer price domestic

# H imposes on Y while F does not retaliate
(xfT0 = (alpha-c)/(2*beta+gamma))
(xhT0 = ((alpha-c)*(2*beta-gamma) +T*gamma)/(4*beta^2-gamma^2))
(yfT0 = (alpha-c)/(2*beta+gamma))
(yhT0 = ((alpha-c)*(2*beta-gamma) -2*T*beta)/(4*beta^2-gamma^2))
# verify tariff war prices > 0
(pxfT0 = alpha -beta*xfT0 -gamma*yfT0)#consumer price export
(sxfT0 = pxfT0 )# seller price export (no tariff)
(pxhT0 = alpha -beta*xhT0 -gamma*yhT0)#consumer price domestic
(pyhT0 = alpha -beta*yhT0 -gamma*xhT0)#consumer price export
(syhT0 = pyhT0 -T)# seller price export
(pyfT0 = alpha -beta*yfT0 -gamma*xfT0)#consumer price domestic

# make it a data frame
(x1.df = data.frame(lambda.vec, xh.vec, xf.vec, xh00, xfTT))

ggplot(x1.df, aes(x=lambda.vec)) +geom_line(aes(y=xh2.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=xf2.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=xh00), linetype="longdash", linewidth=1.2, color="blue") +annotate("text", x=0.55, y=xh00+0.55, label=TeX("$x_H=x_F$ (free trade: $t_H^Y=t_F^X=0$)"), size=8, color="blue", angle=0) +geom_line(aes(y=xfTT), linetype="longdash", linewidth=1.2, color="blue") +annotate("text", x=0.6, y=xfTT+0.55, label=TeX("$x_F$ (tariff war: $t_H^Y=t_F^X=T$)"), size=8, color="blue", angle=0) +geom_line(aes(y=xhTT), linetype="longdash", linewidth=1.2, color="blue") +annotate("text", x=0.6, y=xhTT+0.55, label=TeX("$x_H$ (when $t_H^Y=T$)"), size=8, color="blue", angle=0) + scale_x_continuous(breaks = seq(0,1,0.1)) + scale_y_continuous(breaks = seq(0,15,1)) +labs(x=TeX("Probability $\\lambda$ of an import tariff in country $H$"), y=TeX("Firm X's unit sales: $x_H$ (domestic) and $x_F$ (export)")) +theme(axis.text.x = element_text(size = 14, color = "black"),  axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +geom_vline(xintercept = lambda_hat_x2, color = "red", linewidth = 1.2, linetype = "solid") +annotate("text", x = lambda_hat_x2+0.02, y = 10, label = TeX("$\\hat{\\lambda}^X$"), size = 8, color="red") +annotate("text", x=0, y=7, label="No import tariffs (free trade)", size=8, color="red", angle=90) +annotate("text", x=1.01, y=7.5, label=TeX("Import tariff in country H with probability $\\lambda =1$"), size=8, color="red", angle=90) +annotate("text", x=0.3, y=10, label=TeX("$x_F$ (exports)"), size=8, color="black", angle=0) +annotate("text", x=0.3, y=13.5, label=TeX("$x_H$ (domestic)"), size=8, color="black", angle=0)

#Info for figure 4 caption
round(lambda_hat_x2,2)

#End: Figure 4 (certain sales)####

#+++++++++++++++++++

#Begin: Figure 5: (certainty equivalent profits)####
# expected profit with certain sales (section 6 in the paper)

# profits under free trade, eq (20) in the paper
(profitx00 = (2*beta*(alpha-c)^2)/((2*beta+gamma)^2))
#
(profity00 = (2*beta*(alpha-c)^2)/((2*beta+gamma)^2))

# profits under tariff war, eq (21)
(profitxTT = beta*(T^2*(4*beta^2+gamma^2) -2*T*(alpha-c)*(2*beta-gamma)^2 +2*(alpha-c)^2 *(2*beta-gamma)^2)/((4*beta^2-gamma^2)^2))
#
(profityTT = beta*(T^2*(4*beta^2+gamma^2) -2*T*(alpha-c)*(2*beta-gamma)^2 +2*(alpha-c)^2 *(2*beta-gamma)^2)/((4*beta^2-gamma^2)^2))

# Profit under one-side tariff, eq (22)
(profitxT0 = beta*(T^2*gamma^2 +2*T*gamma*(alpha-c)*(2*beta-gamma) +2*(alpha-c)^2 *(2*beta-gamma)^2 ) / ((4*beta^2-gamma^2)^2))
#
(profityT0 = 2*beta*(2*T^2*beta^2 -2*T*beta*(alpha-c)*(2*beta-gamma) +(alpha-c)^2*(2*beta-gamma)^2 ) / ((4*beta^2-gamma^2)^2))

# Certainty equivalent profits [equation (23)]
(ceprofitx.vec = (1-lambda.vec)*profitx00 +lambda.vec*rho1*profitxTT +lambda.vec*(1-rho1)*profitxT0 )
#
(ceprofity.vec = (1-lambda.vec)*profity00 +lambda.vec*rho1*profityTT +lambda.vec*(1-rho1)*profityT0 )

# make it data frame (add certainty-equivalent profits)
rho1 #recall value of rho
(ceprofit.df = data.frame(lambda.vec, profitx.vec, profity.vec, ceprofitx.vec, ceprofity.vec))

ggplot(ceprofit.df, aes(x=lambda.vec)) +geom_line(aes(y=profitx.vec), linetype="solid", linewidth=1.2, color="black") +geom_line(aes(y=profity.vec), linetype="solid", linewidth=1.2, color="blue") +geom_line(aes(y=ceprofitx.vec), linetype="longdash", linewidth=1.2, color="black") +geom_line(aes(y=ceprofity.vec), linetype="longdash", linewidth=1.2, color="blue") +geom_vline(xintercept = lambda_hat_x, color = "black", linewidth = 1.2) +annotate("text", x = lambda_hat_x+0.02, y = 550, label = TeX("$\\hat{\\lambda}^X$"), size = 8, color="black")+geom_vline(xintercept = lambda_hat_y, color = "blue", linewidth = 1.2) +annotate("text", x = lambda_hat_y+0.02, y = 550, label = TeX("$\\hat{\\lambda}^Y$"), size = 8, color="blue") + scale_x_continuous(breaks = seq(0,1,0.1)) + scale_y_continuous(breaks = seq(0,600,25)) +labs(x=TeX("Probability $\\lambda$ of an import tariff in country $H$"), y=TeX("Firms' expected profits and certainty-equivalent profits")) +theme(axis.text.x = element_text(size = 14, color = "black"), axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +annotate("text", x = 0.38, y = 550, label = TeX("$E \\pi^X$ (committed)"), size = 8, color="black") +annotate("text", x = 0.38, y = 465, label = TeX("$E \\pi^Y$ (committed)"), size = 8, color="blue") +annotate("text", x = 0.65, y = 572, label = TeX("$E \\pi^X$ (adjustable)"), size = 8, color="black") +annotate("text", x = 0.65, y = 470, label = TeX("$E \\pi^Y$ (adjustable)"), size = 8, color="blue") +annotate("text", x=0, y=470, label="No import tariffs (free trade)", size=8, color="red", angle=90) +annotate("text", x=1.01, y=480, label=TeX("Tariff in country H with probability $\\lambda =1$"), size=8, color="red", angle=90)

#info for the caption of Figure 5:
rho1
rho2
round(lambda_hat_x,2)# rho=0.5
round(lambda_hat_y,2)# rho=0.5
#
round(lambda_hat_x2,2)# rho=0.9
round(lambda_hat_y2,2)# rho=0.9
#
alpha
beta
gamma
c
T

#End: Figure 5: (certainty equivalent profits)####

#++++++++++++++++++++

#Begin: Figure 6: lambda_hat as function of n####

c_n=40# change from c=60 for exports > when N increases
#
(N.vec = 1:8)# number of firms producing X and Y
#
(lambda_n.vec = ((alpha-c_n)*(N.vec*(beta-gamma) +beta)^2)/(T*(N.vec^2 *(beta^2+gamma^2) +2*N.vec*beta^2 +beta^2)))

# make it a data frame
(lambda_n.df = data.frame(N = N.vec, lambda_hat = lambda_n.vec))

ggplot(lambda_n.df, aes(x=N.vec)) +geom_line(aes(y=lambda_n.vec), linetype="solid", linewidth=1.2, color="black") +geom_point(aes(y=lambda_n.vec),  size=3, color="black") +annotate("text", x=5, y=1.02, label=TeX("Tariff war with probability $\\lambda =1$"), size=8, color="red", angle=0) + scale_x_continuous(breaks = seq(1:10)) + scale_y_continuous(breaks = seq(0,1,0.05)) +labs(y=TeX("Tariff war probability $\\lambda$"), x=TeX("Number of sellers in each industry: N")) +theme(axis.text.x = element_text(size = 14, color = "black"), axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +geom_hline(yintercept = 1, color = "red", linewidth = 1.2, linetype = "longdash") +annotate("text", x = 5, y = 0.7, label = TeX("$E \\pi^X|_{\\lambda =1} = E \\pi^Y|_{\\lambda =1} > E \\pi^X|_{\\lambda} = E \\pi^Y|_{\\lambda} $"), size = 8, color="black") +annotate("text", x = 2.5, y = 0.5, label = TeX("$E \\pi^X|_{\\lambda =1} = E \\pi^Y|_{\\lambda =1} < E \\pi^X|_{\\lambda} = E \\pi^Y|_{\\lambda} $ "), size = 8, color="black") +annotate("text", x = 4.8, y = 0.8, label = TeX("Tariff wars with $\\lambda =1$ yield higher profits than with $\\lambda <1$ "), size = 8, color="black") +annotate("text", x = 6, y = 0.55, label = TeX("$\\lambda > \\widehat{\\lambda}$"), size = 8, color="red") +annotate("text", x = 4.7, y = 0.49, label = TeX("$\\lambda < \\widehat{\\lambda}$"), size = 8, color="red") +annotate("text", x = 8.1, y = 0.48, label = TeX("$\\widehat{\\lambda}$"), size = 8, color="black") 


#Info for Figure 6
round(lambda_n.df,2)
c# unit cost changed

#verify that export levels > 0 at lambda_hat eq (28)
(xfi_lambda_hat.vec = ((alpha-c_n)*(N.vec*(beta-gamma) +beta) -T*beta*lambda_n.vec *(N.vec+1)) / (N.vec^2*(beta^2-gamma^2) +2*N.vec*beta^2 +beta^2))
(yhj_lambda_hat.vec = xfi_lambda_hat.vec)# symmetry)

#verify that domestic levels > 0 at lambda_hat
(xhi_lambda_hat.vec = ((alpha-c_n)*(N.vec*(beta-gamma) +beta) +T*N.vec*gamma*lambda_n.vec) / (N.vec^2*(beta^2-gamma^2) +2*N.vec*beta^2 +beta^2))
(yfj_lambda_hat.vec = xhi_lambda_hat.vec)

# export prices at lambda hat, verify > 0
(pxfi_lambda_hat.vec = alpha -beta*xfi_lambda_hat.vec -gamma*yfj_lambda_hat.vec)
(sxfi_lambda_hat.vec = pxfi_lambda_hat.vec-T)

#verify that export levels > 0 at lambda=1, again eq (28)
(xfi_lambda_1.vec = ((alpha-c_n)*(N.vec*(beta-gamma) +beta) -T*beta*1*(N.vec+1)) / (N.vec^2*(beta^2-gamma^2) +2*N.vec*beta^2 +beta^2))
(yhj_lambda_1.vec = xfi_lambda_1.vec)# symmetry)

#verify that domestic levels > 0 at lambda=1
(xhi_lambda_1.vec = ((alpha-c_n)*(N.vec*(beta-gamma) +beta) +T*N.vec*gamma*1) / (N.vec^2*(beta^2-gamma^2) +2*N.vec*beta^2 +beta^2))
(yfj_lambda_1.vec = xhi_lambda_1.vec)

# export prices at lambda =1, verify >0
(pxfi_lambda_1.vec = alpha -beta*xfi_lambda_1.vec -gamma*yfj_lambda_1.vec)
(sxfi_lambda_1.vec = pxfi_lambda_1.vec -T)

#End: Figure 6: lambda_hat as function of n####

#+++++++++++++++++++++

#Begin Figure (not in paper): prices levels####
# T # recall tariff specific rate
# c # recall unit cost
# T+c # realized cost under tariff war
# 
# (pxpy.df = data.frame(lambda.vec, pxh.vec, pxf.vec, sxf.vec))
# #
# ggplot(pxpy.df, aes(x=lambda.vec)) +geom_line(aes(y=pxh.vec), linetype="dotdash", linewidth=1.2, color="blue") +geom_line(aes(y=pxf.vec), linetype="longdash", linewidth=1.2, color="red") +geom_line(aes(y=sxf.vec), linetype="solid", linewidth=1.2, color="black") + scale_x_continuous(breaks = seq(0,1,0.1)) + scale_y_continuous(breaks = seq(60,110,5)) +labs(x=TeX("Probability of tariff war: $\\lambda$"), y=TeX("Domestic and import consumer price and expected seller price")) +theme(axis.text.x = element_text(size = 14, color = "black"),  axis.text.y = element_text(size = 16, color = "black"), text = element_text(size = 20)) +geom_vline(xintercept = lambda_hat, color = "black") +annotate("text", x = lambda_hat+0.013, y = 70, label = TeX("$\\hat{\\lambda}$"), size = 8, color="black") +annotate("text", x = 0.25, y = 96, label = TeX("$p^X_F=p^Y_H$ (consumer import price)"), size = 8, color="red") +annotate("text", x = 0.3, y = 68, label = TeX("$Es^X_F=Es^Y_H$ (expected seller export price)"), size = 8, color="black") +annotate("text", x = 0.35, y = 83, label = TeX("$p^X_H=p^Y_F$ (domestic price)"), size = 8, color="blue") +geom_hline(yintercept =c, linetype = "F1", size=1.2, color="darkgreen") +geom_hline(yintercept =c+T, linetype = "F1", size=1.2, color="darkgreen") +annotate("text", x = 0.3, y = c+1.8, label = TeX("$c$ (unit cost)"), size = 8, color="darkgreen") +annotate("text", x = 0.3, y = c+T-1.8, label = TeX("$c + T$ (unit cost + specific tariff)"), size = 8, color="darkgreen") +geom_segment(mapping = aes(x=lambda_hat-0.01, y=pxf.vec[which.min(profitx.vec)], xend = lambda_hat-0.01, yend = c+T-0.5), arrow = arrow(ends = "both"), size=1.0, color="darkgreen") +geom_segment(mapping = aes(x=lambda_hat-0.01, y=c+0.5, xend = lambda_hat-0.01, yend = pxf.vec[which.min(profitx.vec)]-0.5), arrow = arrow(ends = "both"), size=1.0, color="darkgreen") +annotate("text", x = lambda_hat-0.04, y = 101, label = TeX("(loss)"), size = 7, color="darkgreen", angle=90) +annotate("text", x = lambda_hat-0.04, y = 78, label = TeX("markup: (gain)"), size = 8, color="darkgreen", angle=90)

#End Figure (not in paper): prices levels####
