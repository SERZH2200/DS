#4.8a
data <- scan("/home/serzh112263/Загрузки/jj.dat")
data <- ts(data, start = 1960, frequency = 4)#превращаем в временной ряд, с 1960 года, по 4 квартала
data
plot(data)

diffdata <- diff(data)#x(t) - x(t-1)
diffdata
plot(diffdata)
#Первые разности в основном убрали выраженный восходящий тренд исходного ряда. 
#Изменения EPS колеблются около нуля, а к концу периода размахи этих колебаний заметно увеличиваются.
#В поздние годы также прослеживается сезонность: 
#EPS обычно падает в IV квартале и восстанавливается в I квартале следующего года.

logdata <- log10(data)#логарифмируем, чтобы стабилизировать разброс между кварталами
logdata
plot(logdata)#тренд сохраняется
difflogdata <- diff(logdata)
plot(difflogdata)#тренд удалось устранить однако сезонность все еще прослеживается


acf(difflogdata)

pacf(difflogdata)

ari1 <- arima(logdata, order = c(4,1,0)) 
ari1
ari2 <- arima(logdata, order = c(3,1,0)) 
ari2
ari3 <- arima(logdata, order = c(2,1,0)) 
ari3
ari4 <- arima(logdata, order = c(4,1,1))
ari4
ari5 <- arima(logdata, order = c(4,1,2))
ari5

#4.9 Наша цель — определить p (порядок авторегрессии) и q (порядок скользящего среднего),
#тем самым построив модель ARIMA. При преобразовании данных в логарифм (или ln)
#мы здесь просто строим модель ARIMA для логарифма данных, и результатом прогноза будет логарифм искомого результата. 

#4.10 ковариация Xt с Xt равна 1

#4.11
ts.sim_AR4 <- arima.sim(n = 10000, list(ar = c(0.9, -0.5, .2, -.3)))
plot(ts.sim_AR4)
acf(ts.sim_AR4)
pacf(ts.sim_AR4)

ts.sim_AR3 <- arima.sim(n = 10000, list(ar = c(0.9, -0.5, .2)))
plot(ts.sim_AR3)
acf(ts.sim_AR3)
pacf(ts.sim_AR3)

ts.sim_AR2 <- arima.sim(n = 10000, list(ar = c(0.9, -0.5)))
plot(ts.sim_AR2)
acf(ts.sim_AR2)
pacf(ts.sim_AR2)

ts.sim_AR1 <- arima.sim(n = 10000, list(ar = c(0.9)))
plot(ts.sim_AR1)
acf(ts.sim_AR1)
pacf(ts.sim_AR1)
#В изменениях на графиках наблюдается сильная сезонность, и тренда там нет.

sim_MA4 <- arima.sim(n = 10000, list( ma = c(-1.9, 1.7, -1.5, 1.5)))
plot(sim_MA4)
acf(sim_MA4)
pacf(sim_MA4)
sim_MA3 <- arima.sim(n = 10000, list( ma = c(-1.9, 1.7, -1.5)))
plot(sim_MA3)
acf(sim_MA3)
pacf(sim_MA3)
sim_MA2 <- arima.sim(n = 10000, list( ma = c(-1.9, 1.7)))
plot(sim_MA2)
acf(sim_MA2)
pacf(sim_MA2)

sim_MA1 <- arima.sim(n = 10000, list( ma = c(-1.9)))
plot(sim_MA1)
acf(sim_MA1)
pacf(sim_MA1)
#В изменениях на графиках наблюдается сильная сезонность, и тренда там нет.

