###2012-2022####

#----------------- FUZZY TIME SERIES LEE (Averaged-based) ------------------------

# CATATAN: Script ini menggunakan sumber data yang BERBEDA dari data/ di repo ini.
# Data aslinya punya banyak kolom & mencakup periode 2012-2022 (baris 62:194, kolom ke-3),
# sementara file di folder data/ hanya berisi 1 kolom untuk periode yang lebih pendek.
# File sumber data untuk script ini tidak ikut ter-export dari RStudio Cloud.
# Ganti baris di bawah dengan path file data yang sesuai jika sudah ditemukan:
# data <- read.csv("data/NAMA_FILE_ANDA.csv", header = TRUE)

#Input Data
data<- read.csv(file.choose(),header=T)  # file.choose() = pilih file manual, tidak jalan otomatis/non-interaktif
data <- data[62:194,3]

#Menentukan Nilai Minimum dan Maksimum Data Historis
dmin=min(data);dmin
dmax=max(data);dmax

#Menentukan Himpunan semesta pembicaraan
z1=0
z2=0.01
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
K=round(mean1/2,2);K

#Menghitung Range
R=nilai_max-nilai_min;R

#Menghitung banyaknya himpunan fuzzy
N=round(R/K);N

#Menentukan nilai tengah himpunan fuzzy
u1=seq(nilai_min,nilai_min+K,by=0.01);u1
m1=median(u1);m1

u2=seq(nilai_min+K,nilai_min+(2*K),by=0.01);u2
m2=median(u2);m2

u3=seq(nilai_min+(2*K),nilai_min+(3*K),by=0.01);u3
m3=median(u3);m3

u4=seq(nilai_min+(3*K),nilai_min+(4*K),by=0.01);u4
m4=median(u4);m4

u5=seq(nilai_min+(4*K),nilai_min+(5*K),by=0.01);u5
m5=median(u5);m5

u6=seq(nilai_min+(5*K),nilai_min+(6*K),by=0.01);u6
m6=median(u6);m6

u7=seq(nilai_min+(6*K),nilai_min+(7*K),by=0.01);u7
m7=median(u7);m7

u8=seq(nilai_min+(7*K),nilai_min+(8*K),by=0.01);u8
m8=median(u8);m8

u9=seq(nilai_min+(8*K),nilai_min+(9*K),by=0.01);u9
m9=median(u9);m9

u10=seq(nilai_min+(9*K),nilai_min+(10*K),by=0.01);u10
m10=median(u10);m10

u11=seq(nilai_min+(10*K),nilai_min+(11*K),by=0.01);u11
m11=median(u11);m11

u12=seq(nilai_min+(11*K),nilai_min+(12*K),by=0.01);u11
m12=median(u12);m12

u13=seq(nilai_min+(12*K),nilai_min+(13*K),by=0.01);u13
m13=median(u13);m13

u14=seq(nilai_min+(13*K),nilai_min+(14*K),by=0.01);u14
m14=median(u14);m14

u15=seq(nilai_min+(14*K),nilai_min+(15*K),by=0.01);u15
m15=median(u15);m15

u16=seq(nilai_min+(15*K),nilai_min+(16*K),by=0.01);u15
m16=median(u16);m16

u17=seq(nilai_min+(16*K),nilai_min+(17*K),by=0.01);u17
m17=median(u17);m17

u18=seq(nilai_min+(17*K),nilai_min+(18*K),by=0.01);u18
m18=median(u18);m18

u19=seq(nilai_min+(18*K),nilai_min+(19*K),by=0.01);u19
m19=median(u19);m19

u20=seq(nilai_min+(19*K),nilai_min+(20*K),by=0.01);u20
m20=median(u20);m20

u21=seq(nilai_min+(20*K),nilai_min+(21*K),by=0.01);u21
m21=median(u21);m21

u22=seq(nilai_min+(21*K),nilai_min+(22*K),by=0.01);u22
m22=median(u22);m22

u23=seq(nilai_min+(22*K),nilai_min+(23*K),by=0.01);u23
m23=median(u23);m23

u24=seq(nilai_min+(23*K),nilai_min+(24*K),by=0.01);u24
m24=median(u24);m24

u25=seq(nilai_min+(24*K),nilai_min+(25*K),by=0.01);u25
m25=median(u25);m25

u26=seq(nilai_min+(25*K),nilai_min+(26*K),by=0.01);u26
m26=median(u26);m26

u27=seq(nilai_min+(26*K),nilai_min+(27*K),by=0.01);u27
m27=median(u27);m27

u28=seq(nilai_min+(27*K),nilai_min+(28*K),by=0.01);u28
m28=median(u28);m28

u29=seq(nilai_min+(28*K),nilai_min+(29*K),by=0.01);u29
m29=median(u29);m29

u30=seq(nilai_min+(29*K),nilai_min+(30*K),by=0.01);u30
m30=median(u30);m30

u31=seq(nilai_min+(30*K),nilai_min+(31*K),by=0.01);u31
m31=median(u31);m31

u32=seq(nilai_min+(31*K),nilai_min+(32*K),by=0.01);u32
m32=median(u32);m32

u33=seq(nilai_min+(32*K),nilai_min+(33*K),by=0.01);u33
m33=median(u33);m33

u34=seq(nilai_min+(33*K),nilai_min+(34*K),by=0.01);u34
m34=median(u34);m34

u35=seq(nilai_min+(34*K),nilai_min+(35*K),by=0.01);u35
m35=median(u35);m35

u36=seq(nilai_min+(35*K),nilai_min+(36*K),by=0.01);u36
m36=median(u36);m36

u37=seq(nilai_min+(36*K),nilai_min+(37*K),by=0.01);u37
m37=median(u37);m37

u38=seq(nilai_min+(37*K),nilai_min+(38*K),by=0.01);u38
m38=median(u38);m38

u39=seq(nilai_min+(38*K),nilai_min+(39*K),by=0.01);u39
m39=median(u39);m39

u40=seq(nilai_min+(39*K),nilai_min+(40*K),by=0.01);u40
m40=median(u40);m40

u41=seq(nilai_min+(40*K),nilai_min+(41*K),by=0.01);u41
m41=median(u41);m41

u42=seq(nilai_min+(41*K),nilai_min+(42*K),by=0.01);u42
m42=median(u42);m42

u43=seq(nilai_min+(42*K),nilai_min+(43*K),by=0.01);u43
m43=median(u43);m43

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

Bulan=c("Jan-12","Feb-12","Mar-12","Apr-12",
"Mei-12","Jun-12","Jul-12","Agust-12","Sept-12",
"Okt-12","Nop-12","Des-12","Jan-13","Feb-13",
"Mar-13","Apr-13","Mei-13","Jun-13","Jul-13",
"Agust-13","Sept-13","Okt-13","Nov-13","Des-13",
"Jan-14","Feb-14","Mar-14","Apr-14",
"Mei-14","Jun-14","Jul-14","Agust-14","Sept-14",
"Okt-14","Nop-14","Des-14","Jan-15","Feb-15",
"Mar-15","Apr-15","Mei-15","Jun-15","Jul-15",
"Agust-15","Sept-15","Okt-15","Nov-15","Des-15",
"Jan-16","Feb-16","Mar-16","Apr-16",
"Mei-16","Jun-16","Jul-16","Agust-16","Sept-16",
"Okt-16","Nop-16","Des-16","Jan-17","Feb-17",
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

#Defuzzyfikasi FLRG
yA1=(((1/3)*m1)+((1/3)*m2)+((1/3)*m4));yA1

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
Peramalan_Lee=round(peramalan[-134],2)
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
u1=seq(nilai_min,nilai_min+K,by=0.01);u1
m1=median(u1);m1

u2=seq(nilai_min+K,nilai_min+(2*K),by=0.01);u2
m2=median(u2);m2

u3=seq(nilai_min+(2*K),nilai_min+(3*K),by=0.01);u3
m3=median(u3);m3

u4=seq(nilai_min+(3*K),nilai_min+(4*K),by=0.01);u4
m4=median(u4);m4

u5=seq(nilai_min+(4*K),nilai_min+(5*K),by=0.01);u5
m5=median(u5);m5

u6=seq(nilai_min+(5*K),nilai_min+(6*K),by=0.01);u6
m6=median(u6);m6

u7=seq(nilai_min+(6*K),nilai_min+(7*K),by=0.01);u7
m7=median(u7);m7

u8=seq(nilai_min+(7*K),nilai_min+(8*K),by=0.01);u8
m8=median(u8);m8

u9=seq(nilai_min+(8*K),nilai_min+(9*K),by=0.01);u9
m9=median(u9);m9

u10=seq(nilai_min+(9*K),nilai_min+(10*K),by=0.01);u10
m10=median(u10);m10

u11=seq(nilai_min+(10*K),nilai_min+(11*K),by=0.01);u11
m11=median(u11);m11

u12=seq(nilai_min+(11*K),nilai_min+(12*K),by=0.01);u11
m12=median(u12);m12

u13=seq(nilai_min+(12*K),nilai_min+(13*K),by=0.01);u13
m13=median(u13);m13

u14=seq(nilai_min+(13*K),nilai_min+(14*K),by=0.01);u14
m14=median(u14);m14

u15=seq(nilai_min+(14*K),nilai_min+(15*K),by=0.01);u15
m15=median(u15);m15

u16=seq(nilai_min+(15*K),nilai_min+(16*K),by=0.01);u15
m16=median(u16);m16

u17=seq(nilai_min+(16*K),nilai_min+(17*K),by=0.01);u17
m17=median(u17);m17

u18=seq(nilai_min+(17*K),nilai_min+(18*K),by=0.01);u18
m18=median(u18);m18

u19=seq(nilai_min+(18*K),nilai_min+(19*K),by=0.01);u19
m19=median(u19);m19

u20=seq(nilai_min+(19*K),nilai_min+(20*K),by=0.01);u20
m20=median(u20);m20

u21=seq(nilai_min+(20*K),nilai_min+(21*K),by=0.01);u21
m21=median(u21);m21

u22=seq(nilai_min+(21*K),nilai_min+(22*K),by=0.01);u22
m22=median(u22);m22

u23=seq(nilai_min+(22*K),nilai_min+(23*K),by=0.01);u23
m23=median(u23);m23

u24=seq(nilai_min+(23*K),nilai_min+(24*K),by=0.01);u24
m24=median(u24);m24

u25=seq(nilai_min+(24*K),nilai_min+(25*K),by=0.01);u25
m25=median(u25);m25

u26=seq(nilai_min+(25*K),nilai_min+(26*K),by=0.01);u26
m26=median(u26);m26

u27=seq(nilai_min+(26*K),nilai_min+(27*K),by=0.01);u27
m27=median(u27);m27

u28=seq(nilai_min+(27*K),nilai_min+(28*K),by=0.01);u28
m28=median(u28);m28

u29=seq(nilai_min+(28*K),nilai_min+(29*K),by=0.01);u29
m29=median(u29);m29

u30=seq(nilai_min+(29*K),nilai_min+(30*K),by=0.01);u30
m30=median(u30);m30

u31=seq(nilai_min+(30*K),nilai_min+(31*K),by=0.01);u31
m31=median(u31);m31

u32=seq(nilai_min+(31*K),nilai_min+(32*K),by=0.01);u32
m32=median(u32);m32

u33=seq(nilai_min+(32*K),nilai_min+(33*K),by=0.01);u33
m33=median(u33);m33

u34=seq(nilai_min+(33*K),nilai_min+(34*K),by=0.01);u34
m34=median(u34);m34

u35=seq(nilai_min+(34*K),nilai_min+(35*K),by=0.01);u35
m35=median(u35);m35

u36=seq(nilai_min+(35*K),nilai_min+(36*K),by=0.01);u36
m36=median(u36);m36

u37=seq(nilai_min+(36*K),nilai_min+(37*K),by=0.01);u37
m37=median(u37);m37

u38=seq(nilai_min+(37*K),nilai_min+(38*K),by=0.01);u38
m38=median(u38);m38

u39=seq(nilai_min+(38*K),nilai_min+(39*K),by=0.01);u39
m39=median(u39);m39

u40=seq(nilai_min+(39*K),nilai_min+(40*K),by=0.01);u40
m40=median(u40);m40

u41=seq(nilai_min+(40*K),nilai_min+(41*K),by=0.01);u41
m41=median(u41);m41

u42=seq(nilai_min+(41*K),nilai_min+(42*K),by=0.01);u42
m42=median(u42);m42

u43=seq(nilai_min+(42*K),nilai_min+(43*K),by=0.01);u43
m43=median(u43);m43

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

Bulan=c("Jan-12","Feb-12","Mar-12","Apr-12",
"Mei-12","Jun-12","Jul-12","Agust-12","Sept-12",
"Okt-12","Nop-12","Des-12","Jan-13","Feb-13",
"Mar-13","Apr-13","Mei-13","Jun-13","Jul-13",
"Agust-13","Sept-13","Okt-13","Nov-13","Des-13",
"Jan-14","Feb-14","Mar-14","Apr-14",
"Mei-14","Jun-14","Jul-14","Agust-14","Sept-14",
"Okt-14","Nop-14","Des-14","Jan-15","Feb-15",
"Mar-15","Apr-15","Mei-15","Jun-15","Jul-15",
"Agust-15","Sept-15","Okt-15","Nov-15","Des-15",
"Jan-16","Feb-16","Mar-16","Apr-16",
"Mei-16","Jun-16","Jul-16","Agust-16","Sept-16",
"Okt-16","Nop-16","Des-16","Jan-17","Feb-17",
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

