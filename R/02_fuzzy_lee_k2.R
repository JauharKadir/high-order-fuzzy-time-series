###2018-2023####

#----------------- FUZZY TIME SERIES LEE------------------------
  
#Input Data
data<- read.csv('Koridor_2_Feb.csv', header=TRUE)
data <- data[,1]
data
  
#Menentukan Nilai Minimum dan Maksimum Data Historis
dmin=min(data);dmin
dmax=max(data);dmax
  
#Menentukan Himpunan semesta pembicaraan
z1=0
z2=100
nilai_min=dmin-z1;nilai_min
nilai_max=dmax+z2;nilai_max

#Menghitung selisih absolut
n=length(data)
selisih=array(NA,dim=c(n))
for (i in 1:n){
  selisih[i]=abs(data[i+1]-data[i])
}
selisih

#Rata-rata selisih absolut
mean1=round(mean(selisih,na.rm=TRUE),digits=2);mean1

#Menentukan panjang interval
K=round(mean1/2);K

#Menghitung Range
R=nilai_max-nilai_min;R

#Menghitung banyaknya himpunan fuzzy
N=round(R/K);N

#Menentukan nilai tengah himpunan fuzzy
u1=seq(nilai_min,nilai_min+K);u1
m1=median(u1);m1

u2=seq(nilai_min+K,nilai_min+(2*K));u2
m2=median(u2);m2

u3=seq(nilai_min+(2*K),nilai_min+(3*K));u3
m3=median(u3);m3

u4=seq(nilai_min+(3*K),nilai_min+(4*K));u4
m4=median(u4);m4

u5=seq(nilai_min+(4*K),nilai_min+(5*K));u5
m5=median(u5);m5

u6=seq(nilai_min+(5*K),nilai_min+(6*K));u6
m6=median(u6);m6

u7=seq(nilai_min+(6*K),nilai_min+(7*K));u7
m7=median(u7);m7

u8=seq(nilai_min+(7*K),nilai_min+(8*K));u8
m8=median(u8);m8

u9=seq(nilai_min+(8*K),nilai_min+(9*K));u9
m9=median(u9);m9

u10=seq(nilai_min+(9*K),nilai_min+(10*K));u10
m10=median(u10);m10

u11=seq(nilai_min+(10*K),nilai_min+(11*K));u11
m11=median(u11);m11

u12=seq(nilai_min+(11*K),nilai_min+(12*K));u11
m12=median(u12);m12

u13=seq(nilai_min+(12*K),nilai_min+(13*K));u13
m13=median(u13);m13

u14=seq(nilai_min+(13*K),nilai_min+(14*K));u14
m14=median(u14);m14

u15=seq(nilai_min+(14*K),nilai_min+(15*K));u15
m15=median(u15);m15

u16=seq(nilai_min+(15*K),nilai_min+(16*K));u15
m16=median(u16);m16

u17=seq(nilai_min+(16*K),nilai_min+(17*K));u17
m17=median(u17);m17

u18=seq(nilai_min+(17*K),nilai_min+(18*K));u18
m18=median(u18);m18

u19=seq(nilai_min+(18*K),nilai_min+(19*K));u19
m19=median(u19);m19


#Fuzzyfikasi data historis
n=length(data)
hasil=array(NA,dim=c(n))
for (i in 1:n){
  hasil[i]=if(data[i]>=2865.99 & data[i]<4702.87){print("A1")}
  else if(data[i]>=4702.87 & data[i]<6539.75){print("A2")}
  else if(data[i]>=6539.75 & data[i]<8376.63){print("A3")}
  else if(data[i]>=8376.63 & data[i]<10213.51){print("A4")}
  else if(data[i]>=10213.51 & data[i]<12050.39){print("A5")}
  else if(data[i]>=12050.39 & data[i]<13887.27){print("A6")}
  else if(data[i]>=13887.27 & data[i]<15724.15){print("A7")}
  else if(data[i]>=15724.15 & data[i]<17561.03){print("A8")}
  else if(data[i]>=17561.03 & data[i]<19397.91){print("A9")}
  else if(data[i]>=19397.91 & data[i]<21234.79){print("A10")}
  else if(data[i]>=21234.79 & data[i]<23071.67){print("A11")}
  else if(data[i]>=23071.67 & data[i]<24908.55){print("A12")}
  else if(data[i]>=24908.55 & data[i]<26745.43){print("A13")}
  else if(data[i]>=26745.43 & data[i]<28582.31){print("A14")}
  else if(data[i]>=28582.31 & data[i]<30419.19){print("A15")}
  else if(data[i]>=30419.19 & data[i]<32256.07){print("A16")}
  else if(data[i]>=32256.07 & data[i]<34092.95){print("A17")}
  else if(data[i]>=34092.95 & data[i]<35929.83){print("A18")}
  else if(data[i]>=35929.83 & data[i]<37766.71){print("A19")}
}

#FLR
#Penentuan Current State
fuzzifikasi=hasil
n=length(fuzzifikasi)
cs=array(NA,dim=c(n))
for (i in 1:n){
  cs[i+1]=fuzzifikasi[i]}
cs

#Penentuan next state
ns=array(NA,dim=c(n))
for(i in 1:n){
  ns[i+1]=fuzzifikasi[i+1]
}
ns

Bulan=c("Jan-18","Feb-18","Mar-18","Apr-18",
        "Mei-18","Jun-18","Jul-18","Agust-18","Sept-18",
        "Okt-18","Nop-18","Des-18","Jan-19","Feb-19",
        "Mar-19","Apr-19","Mei-19","Jun-19","Jul-19",
        "Agust-19","Sept-19","Okt-19","Nov-19","Des-19",
        "Jan-20","Feb-20","Mar-20","Apr-20",
        "Mei-20","Jun-20","Jul-20","Agust-20","Sept-20",
        "Okt-20","Nop-20","Des-20","Jan-21","Feb-21",
        "Mar-21","Apr-21","Mei-21","Jun-21","Jul-21",
        "Agust-21","Sept-21","Okt-21","Nov-21","Des-21",
        "Jan-22","Feb-22","Mar-22","Apr-22",
        "Mei-22","Jun-22","Jul-22","Agust-22","Sept-22",
        "Okt-22","Nop-22","Des-22","Jan-17","Feb-17",
        "Mar-17","Apr-17","Mei-17","Jun-17","Jul-17",
        "Agust-17","Sept-17","Okt-17","Nov-17","Des-17",
        "Jan-18","Feb-18","Mar-18","Apr-18",
        "Mei-18","Jun-18","Jul-18","Agust-18","Sept-18",
        "Okt-18","Nop-18","Des-18","Jan-19","Feb-19",
        "Mar-19","Apr-19","Mei-19","Jun-19","Jul-19",
        "Agust-19","Sept-19","Okt-19","Nov-19","Des-19",
        "Jan-20","Feb-20","Mar-20","Apr-20",
        "Mei-20","Jun-20","Jul-20","Agust-20","Sept-20",
        "Okt-20","Nop-20","Des-20","Jan-21","Feb-21",
        "Mar-21","Apr-21","Mei-21","Jun-21","Jul-21",
        "Agust-21","Sept-21","Okt-21","Nov-21","Des-21",
        "Jan-22","Feb-22","Mar-22","Apr-22","Mei-22",
        "Jun-22","Jul-22","Agust-22","Sept-22","Okt-22","Nov-22","Des-22","Jan-23")

waktu=Bulan
current_state=cs[-134]
next_state=ns[-134]
Tabel_FLR=data.frame(waktu,data,fuzzifikasi,current_state,next_state)
Tabel_FLR

#Pembentukan FLRG
FLRG=Tabel_FLR[order(current_state),]
FLRG

#Defuzzyfikasi FLRG(bedanya lee sama chen disini)
yA1=(((2/4)*m1)+((1/4)*m2)+((1/4)*m3));yA1

yA2=((1/8)*m1)+((4/8)*m2)+((3/8)*m3);yA2

yA3=((2/5)*m2)+((1/5)*m3)+((2/5)*m4);yA3

yA4=((1/5)*m1)+((1/5)*m2)+((1/5)*m3)+((1/5)*m6)+((1/5)*m7);yA4

yA5=m5;yA5

yA6=m7;yA6

yA7=((1/5)*m4)+((1/5)*m8)+((1/5)*m9)+((1/5)*m11)+((1/5)*m12);yA7

yA8=((1/5)*m4)+((1/5)*m7)+((2/5)*m9)+((1/5)*m11); yA8

yA9=((1/14)*m7)+((3/14)*m8)+((3/14)*m9)+((3/14)*m10)+((2/14)*m11)+((1/14)*m13)+((1/14)*m14); yA9

yA10=(((4/9)*m9)+((2/9)*m10)+((2/9)*m12)+((1/9)*m13));yA10

yA11=(((2/9)*m9)+((2/9)*m10)+((4/9)*m11)+((1/9)*m15));yA11

yA12=(((1/11)*m8)+((2/11)*m9)+((1/11)*m10)+((1/11)*m11)+((4/11)*m12)+((2/11)*m13));yA12

yA13=(((3/9)*m12)+((2/9)*m13)+((4/9)*m14));yA13

yA14=(((1/7)*m7)+((2/7)*m13)+((2/7)*m15)+((1/7)*m18)+((1/7)*m21)); yA14

yA15=(((1/3)*m13)+((2/3)*m18)); yA15

yA16=m16; yA16

yA17=(m14+m24)/2; yA17

yA18=((2/4)*m17)+((1/4)*m18)+((1/4)*m22); yA18

yA19=m19; yA19

yA20=m21; yA20

yA21=((1/4)*m14)+((1/4)*m22)+((1/4)*m24)+((1/4)*m30); yA21

yA22=((1/3)*m21)+((1/3)*m24)+((1/3)*m27);yA22

yA23=m22; yA23

yA24=((1/6)*m12)+((1/6)*m20)+((1/6)*m21)+((1/6)*m23)+((1/6)*m24)+((1/6)*m25);yA24

yA25=m26;yA25

yA26=((1/3)*m24)+((2/3)*m26);yA26

yA27=m42;yA27

yA28=m24;yA28

yA29=m28;yA29

yA30=m24;yA30

yA31=m29;yA31

yA32=m32;yA32

yA33=m31;yA33

yA34=m33;yA34

yA35=m35;yA35

yA36=m36;yA36

yA37=m37;yA37

yA38=m38;yA38

yA39=((1/3)*m34)+((2/3)*m39);yA39

yA40=m39;yA40

yA41=m41;yA41

yA42=m43;yA42

yA43=m40;yA43

#Defuzzifikasi Lee Data Historis
n=length(Tabel_FLR$fuzzifikasi)
peramalan=array(NA,dim=c(n))
for(i in 1:n){
  peramalan[i+1]=if(Tabel_FLR$fuzzifikasi[i]=="A1"){print(yA1)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A2"){print(yA2)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A3"){print(yA3)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A4"){print(yA4)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A5"){print(yA5)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A6"){print(yA6)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A7"){print(yA7)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A8"){print(yA8)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A9"){print(yA9)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A10"){print(yA10)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A11"){print(yA11)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A12"){print(yA12)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A13"){print(yA13)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A14"){print(yA14)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A15"){print(yA15)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A16"){print(yA16)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A17"){print(yA17)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A18"){print(yA18)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A19"){print(yA19)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A20"){print(yA20)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A21"){print(yA21)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A22"){print(yA22)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A23"){print(yA23)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A24"){print(yA24)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A25"){print(yA25)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A26"){print(yA26)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A27"){print(yA27)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A28"){print(yA28)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A29"){print(yA29)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A30"){print(yA30)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A31"){print(yA31)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A32"){print(yA32)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A33"){print(yA33)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A34"){print(yA34)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A35"){print(yA35)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A36"){print(yA36)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A37"){print(yA37)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A38"){print(yA38)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A39"){print(yA39)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A40"){print(yA40)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A41"){print(yA41)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A42"){print(yA42)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A43"){print(yA43)}
}
Peramalan_Lee=round(peramalan[-63])
Tabel_Akhir_Peramalan_Lee= data.frame(Tabel_FLR,Peramalan_Lee)
Tabel_Akhir_Peramalan_Lee

Peramalan_Lee_Feb2023=yA24
Peramalan_Lee_Feb2023

#MAPE
data_akhir=Tabel_Akhir_Peramalan_Lee[-1,]
D1=c(data_akhir$data)
y1=c(data_akhir$Peramalan_Lee)
n=length(D1)
error=round(abs(D1-y1)/D1,digits=3);error
jumlah_error=sum(error);jumlah_error
mape=round(jumlah_error/n*100,digits=3);mape

library(forecast)
library(FitAR)
library(lmtest)
library(tseries)
library(psych)
library(ggplot2)

aktual	<- ts(data,start=c(2012,1,1),frequency=12);aktual
forecast	<- ts(y1,start=c(2012,2,1),frequency=12);forecast

ts.plot(aktual,ylab="Inflasi",main="Plot Data Aktual dan Peramalan \n Fuzzy Time Series Lee",col="blue",lwd=4) 
par(new=TRUE)
ts.plot(forecast,col="red",lwd=4)
axis(side=4)
legend("topleft", c("data aktual", "data ramalan"), col=c("blue", "red"),lty=c(1,2)) 


#----------------- FUZZY TIME SERIES CHEN------------------------

#Input Data
data<- read.csv(file.choose(),header=T)
data <- data[62:194,3]

#Statistika Deskriptif
dmin=min(data);dmin
dmax=max(data);dmax

#Menentukan semesta pembicaraan
z1=0
z2=0.08
nilai_min=dmin-z1;nilai_min
nilai_max=dmax+z2;nilai_max

#Menghitung Range
R=nilai_max-nilai_min;R

#Menghitung selisih absolute
n=length(data)
selisih=array(NA,dim=c(n))
for (i in 1:n){
  selisih[i]=abs(data[i+1]-data[i])
}
selisih

mean1=round(mean(selisih,na.rm=TRUE),digits=2);mean1

#Menentukan basis interval
K=round(mean1/2,2);K

#Menghitung banyaknya himpunan fuzzy
N=ceiling(R/K);N

#Menentukan nilai tengah himpunan fuzzy
u1=seq(nilai_min,nilai_min+K);u1
m1=median(u1);m1

u2=seq(nilai_min+K,nilai_min+(2*K));u2
m2=median(u2);m2

u3=seq(nilai_min+(2*K),nilai_min+(3*K));u3
m3=median(u3);m3

u4=seq(nilai_min+(3*K),nilai_min+(4*K));u4
m4=median(u4);m4

u5=seq(nilai_min+(4*K),nilai_min+(5*K));u5
m5=median(u5);m5

u6=seq(nilai_min+(5*K),nilai_min+(6*K));u6
m6=median(u6);m6

u7=seq(nilai_min+(6*K),nilai_min+(7*K));u7
m7=median(u7);m7

u8=seq(nilai_min+(7*K),nilai_min+(8*K));u8
m8=median(u8);m8

u9=seq(nilai_min+(8*K),nilai_min+(9*K));u9
m9=median(u9);m9

u10=seq(nilai_min+(9*K),nilai_min+(10*K));u10
m10=median(u10);m10

u11=seq(nilai_min+(10*K),nilai_min+(11*K));u11
m11=median(u11);m11

u12=seq(nilai_min+(11*K),nilai_min+(12*K));u11
m12=median(u12);m12

u13=seq(nilai_min+(12*K),nilai_min+(13*K));u13
m13=median(u13);m13

u14=seq(nilai_min+(13*K),nilai_min+(14*K));u14
m14=median(u14);m14

u15=seq(nilai_min+(14*K),nilai_min+(15*K));u15
m15=median(u15);m15

u16=seq(nilai_min+(15*K),nilai_min+(16*K));u15
m16=median(u16);m16

u17=seq(nilai_min+(16*K),nilai_min+(17*K));u17
m17=median(u17);m17

u18=seq(nilai_min+(17*K),nilai_min+(18*K));u18
m18=median(u18);m18

u19=seq(nilai_min+(18*K),nilai_min+(19*K));u19
m19=median(u19);m19

u20=seq(nilai_min+(19*K),nilai_min+(20*K));u20
m20=median(u20);m20

u21=seq(nilai_min+(20*K),nilai_min+(21*K));u21
m21=median(u21);m21



#Fuzzyfikasi data historis
n=length(data)
hasil=array(NA,dim=c(n))
for (i in 1:n){
  hasil[i]=if(data[i]>=1.43 & data[i]<1.63){print("A1")}
  else if(data[i]>=1.63 & data[i]<1.83){print("A2")}
  else if(data[i]>=1.83 & data[i]<2.03){print("A3")}
  else if(data[i]>=2.03 & data[i]<2.23){print("A4")}
  else if(data[i]>=2.23 & data[i]<2.43){print("A5")}
  else if(data[i]>=2.43 & data[i]<2.63){print("A6")}
  else if(data[i]>=2.63 & data[i]<2.83){print("A7")}
  else if(data[i]>=2.83 & data[i]<3.03){print("A8")}
  else if(data[i]>=3.03 & data[i]<3.23){print("A9")}
  else if(data[i]>=3.23 & data[i]<3.43){print("A10")}
  else if(data[i]>=3.43 & data[i]<3.63){print("A11")}
  else if(data[i]>=3.63 & data[i]<3.83){print("A12")}
  else if(data[i]>=3.83 & data[i]<4.03){print("A13")}
  else if(data[i]>=4.03 & data[i]<4.23){print("A14")}
  else if(data[i]>=4.23 & data[i]<4.43){print("A15")}
  else if(data[i]>=4.43 & data[i]<4.63){print("A16")}
  else if(data[i]>=4.63 & data[i]<4.83){print("A17")}
  else if(data[i]>=4.83 & data[i]<5.03){print("A18")}
  else if(data[i]>=5.03 & data[i]<5.23){print("A19")}
  else if(data[i]>=5.23 & data[i]<5.43){print("A20")}
  else if(data[i]>=5.43 & data[i]<5.63){print("A21")}
  else if(data[i]>=5.63 & data[i]<5.83){print("A22")}
  else if(data[i]>=5.83 & data[i]<6.03){print("A23")}
  else if(data[i]>=6.03 & data[i]<6.23){print("A24")}
  else if(data[i]>=6.23 & data[i]<6.43){print("A25")}
  else if(data[i]>=6.43 & data[i]<6.63){print("A26")}
  else if(data[i]>=6.63 & data[i]<6.83){print("A27")}
  else if(data[i]>=6.83 & data[i]<7.03){print("A28")}
  else if(data[i]>=7.03 & data[i]<7.23){print("A29")}
  else if(data[i]>=7.23 & data[i]<7.43){print("A30")}
  else if(data[i]>=7.43 & data[i]<7.63){print("A31")}
  else if(data[i]>=7.63 & data[i]<7.83){print("A32")}
  else if(data[i]>=7.83 & data[i]<8.03){print("A33")}
  else if(data[i]>=8.03 & data[i]<8.23){print("A34")}
  else if(data[i]>=8.23 & data[i]<8.43){print("A35")}
  else if(data[i]>=8.43 & data[i]<8.63){print("A36")}
  else if(data[i]>=8.63 & data[i]<8.83){print("A37")}
  else if(data[i]>=8.83 & data[i]<9.03){print("A38")}
  else if(data[i]>=9.03 & data[i]<9.23){print("A39")}
  else if(data[i]>=9.23 & data[i]<9.43){print("A40")}
  else if(data[i]>=9.43 & data[i]<9.63){print("A41")}
  else if(data[i]>=9.63 & data[i]<9.83){print("A42")}
  else if(data[i]>=9.83 & data[i]<10.03){print("A43")}
}

#FLR
#Penentuan Current State
fuzzifikasi=hasil
n=length(fuzzifikasi)
cs=array(NA,dim=c(n))
for (i in 1:n){
  cs[i+1]=fuzzifikasi[i]}
cs

#Penentuan next state
ns=array(NA,dim=c(n))
for(i in 1:n){
  ns[i+1]=fuzzifikasi[i+1]
}
ns

Bulan=c("Jan-18","Feb-18","Mar-18","Apr-18",
        "Mei-18","Jun-18","Jul-18","Agust-18","Sept-18",
        "Okt-18","Nop-18","Des-18","Jan-19","Feb-19",
        "Mar-19","Apr-19","Mei-19","Jun-19","Jul-19",
        "Agust-19","Sept-19","Okt-19","Nov-19","Des-19",
        "Jan-20","Feb-20","Mar-20","Apr-20",
        "Mei-20","Jun-20","Jul-20","Agust-20","Sept-20",
        "Okt-20","Nop-20","Des-20","Jan-21","Feb-21",
        "Mar-21","Apr-21","Mei-21","Jun-21","Jul-21",
        "Agust-21","Sept-21","Okt-21","Nov-21","Des-21",
        "Jan-22","Feb-22","Mar-22","Apr-22",
        "Mei-22","Jun-22","Jul-22","Agust-22","Sept-22",
        "Okt-22","Nop-22","Des-22","Jan-23","Feb-23")

waktu=Bulan
current_state=cs[-63]
next_state=ns[-63]
Tabel_FLR=data.frame(waktu,data,fuzzifikasi,current_state,next_state)
Tabel_FLR

#Pembentukan FLRG
FLRG=Tabel_FLR[order(current_state),]
FLRG

#Defuzzyfikasi FLRG
yA1=(m1+m2+m4)/3;yA1

yA2=(m1+m2+m3)/3;yA2

yA3=(m2+m3+m4)/3;yA3

yA4=(m1+m2+m3+m6+m7)/5;yA4

yA5=m5;yA5

yA6=m7;yA6

yA7=(m4+m8+m9+m11+m12)/5;yA7

yA8=(m4+m7+m9+m11)/4; yA8

yA9=(m7+m8+m9+m10+m11+m13+m14)/7; yA9

yA10=(m9+m10+m12+m13)/4;yA10

yA11=(m9+m10+m11+m15)/4;yA11

yA12=(m8+m9+m10+m11+m12+m13)/6;yA12

yA13=(m12+m13+m14)/3;yA13

yA14=(m7+m13+m15+m18+m21)/5; yA14

yA15=(m13+m18)/2; yA15

yA16=m16; yA16

yA17=(m14+m24)/2; yA17

yA18=(m17+m18+m22)/3; yA18

yA19=m19; yA19

yA20=m21; yA20

yA21=(m14+m22+m24+m30)/4; yA21

yA22=(m21+m24+m27)/3;yA22

yA23=m22; yA23

yA24=(m12+m20+m21+m23+m24+m25)/6;yA24

yA25=m26;yA25

yA26=(m24+m26)/2;yA26

yA27=m42;yA27

yA28=m24;yA28

yA29=m28;yA29

yA30=m24;yA30

yA31=m29;yA31

yA32=m32;yA32

yA33=m31;yA33

yA34=m33;yA34

yA35=m35;yA35

yA36=m36;yA36

yA37=m37;yA37

yA38=m38;yA38

yA39=(m34+m39)/2;yA39

yA40=m39;yA40

yA41=m41;yA41

yA42=m43;yA42

yA43=m40;yA43

#Defuzzifikasi Chen Data Historis
n=length(Tabel_FLR$fuzzifikasi)
peramalan=array(NA,dim=c(n))
for(i in 1:n){
  peramalan[i+1]=if(Tabel_FLR$fuzzifikasi[i]=="A1"){print(yA1)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A2"){print(yA2)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A3"){print(yA3)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A4"){print(yA4)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A5"){print(yA5)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A6"){print(yA6)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A7"){print(yA7)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A8"){print(yA8)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A9"){print(yA9)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A10"){print(yA10)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A11"){print(yA11)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A12"){print(yA12)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A13"){print(yA13)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A14"){print(yA14)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A15"){print(yA15)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A16"){print(yA16)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A17"){print(yA17)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A18"){print(yA18)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A19"){print(yA19)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A20"){print(yA20)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A21"){print(yA21)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A22"){print(yA22)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A23"){print(yA23)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A24"){print(yA24)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A25"){print(yA25)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A26"){print(yA26)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A27"){print(yA27)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A28"){print(yA28)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A29"){print(yA29)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A30"){print(yA30)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A31"){print(yA31)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A32"){print(yA32)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A33"){print(yA33)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A34"){print(yA34)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A35"){print(yA35)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A36"){print(yA36)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A37"){print(yA37)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A38"){print(yA38)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A39"){print(yA39)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A40"){print(yA40)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A41"){print(yA41)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A42"){print(yA42)}
  else if(Tabel_FLR$fuzzifikasi[i]=="A43"){print(yA43)}
}

Peramalan_Chen=round(peramalan[-134],2)
Tabel_Akhir_Peramalan_Chen= data.frame(Tabel_FLR,Peramalan_Chen)
Tabel_Akhir_Peramalan_Chen

Peramalan_Chen_Feb2023=yA24
Peramalan_Chen_Feb2023

#MAPE
data_akhir=Tabel_Akhir_Peramalan_Chen[-1,]
D1=c(data_akhir$data)
y1=c(data_akhir$Peramalan_Chen)
n=length(D1)
error=round(abs(D1-y1)/D1,digits=3);error
jumlah_error=sum(error);jumlah_error
mape=round(jumlah_error/n*100,digits=3);mape

Bulan=c("Feb-20","Mar-20","Apr-20",
        "Mei-20","Jun-20","Jul-20","Agust-20","Sept-20",
        "Okt-20","Nop-20","Des-20","Jan-21","Feb-21",
        "Mar-21","Apr-21","Mei-21","Jun-21","Jul-21",
        "Agust-21","Sept-21","Okt-21","Nov-21","Des-21",
        "Jan-22","Feb-22","Mar-22","Apr-22","Mei-22",
        "Jun-22","Jul-22","Agust-22")
Tahun<-c(1:127)
plot(Tahun,D1, type="l", col="blue", ylab="Inflasi")
par(new=TRUE)
plot(Tahun, y1,type="l",col="red", lty=2, xaxt="n", yaxt="n")
axis(side=4)
legend("topleft", c("data aktual", "data ramalan"), col=c("blue", "red"),lty=c(1,2)) 



