#Input Data
data<- read.csv('Koridor_2_Feb.csv', header=TRUE)
data <- data[,1]
data

#Menentukan Nilai Minimum dan Maksimum Data Historis
dmin=min(data);dmin
dmax=max(data);dmax

#Menentukan Himpunan semesta pembicaraan
z1=0
z2=10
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
  hasil[i]=if(data[i]>=2866 & data[i]<4703){print("A1")}
  else if(data[i]>=4703 & data[i]<6540){print("A2")}
  else if(data[i]>=6540 & data[i]<8377){print("A3")}
  else if(data[i]>=8377 & data[i]<10214){print("A4")}
  else if(data[i]>=10214 & data[i]<12051){print("A5")}
  else if(data[i]>=12051 & data[i]<13888){print("A6")}
  else if(data[i]>=13888 & data[i]<15725){print("A7")}
  else if(data[i]>=15725 & data[i]<17562){print("A8")}
  else if(data[i]>=17562 & data[i]<19399){print("A9")}
  else if(data[i]>=19399 & data[i]<21236){print("A10")}
  else if(data[i]>=21236 & data[i]<23073){print("A11")}
  else if(data[i]>=23073 & data[i]<24910){print("A12")}
  else if(data[i]>=24910 & data[i]<26747){print("A13")}
  else if(data[i]>=26747 & data[i]<28584){print("A14")}
  else if(data[i]>=28584 & data[i]<30421){print("A15")}
  else if(data[i]>=30421 & data[i]<32258){print("A16")}
  else if(data[i]>=32258 & data[i]<34095){print("A17")}
  else if(data[i]>=34095 & data[i]<35932){print("A18")}
  else if(data[i]>=35932 & data[i]<37769){print("A19")}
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
yA1=(m1+m2+m3)/3;yA1

yA2=m3;yA2

yA3=(m1+m2+m3+m4)/4;yA3

yA4=(m3+m4+m9)/3;yA4
yA5=m5;yA5

yA6=m6;yA6

yA7=m7;yA7

yA8=(m1+m9+m12+m13+m15)/5; yA8

yA9=(m8+m9+m10+m11)/4; yA9

yA10=(m8+m11)/2;yA10

yA11=(m8+m14)/2;yA11

yA12=(m8+m9+m10+m13+m15+m17)/5;yA12

yA13=(m9+m12+m13+m15)/4;yA13

yA14=(m9+m12+m14)/3; yA14

yA15=(m8+m12+m14+m19)/2; yA15

yA16=(m16+m17)/2; yA16

yA17=(m15+m16+m17)/3; yA17

yA18=m18; yA18

yA19=(m15+m19)/2; yA19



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
}

Peramalan_Lee=round(peramalan[-63])
Tabel_Akhir_Peramalan_Lee= data.frame(Tabel_FLR,Peramalan_Lee)
Tabel_Akhir_Peramalan_Lee

Peramalan_Lee_Mar2023=yA8
Peramalan_Lee_Mar2023

#MAPE
data_akhir=Tabel_Akhir_Peramalan_Lee[-1,]
D1=c(data_akhir$data)
y1=c(data_akhir$Peramalan_Lee)
n=length(D1)
error=round(abs(D1-y1)/D1,digits=3);error
jumlah_error=sum(error);jumlah_error
mape=round(jumlah_error/n*100,digits=3);mape
