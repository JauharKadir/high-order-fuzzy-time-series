#Input Data
data<- read.csv('Koridor_2_JP.csv', header=TRUE)
data <- data[,1]
data

#Menentukan Nilai Minimum dan Maksimum Data Historis
dmin=min(data);dmin
dmax=max(data);dmax

#Menentukan Himpunan semesta pembicaraan
D1=0
D2=100
nilai_min=dmin-D1;nilai_min
nilai_max=dmax+D2;nilai_max

#Menghitung Range
R=nilai_max-nilai_min;R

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
K=1900

#Menghitung banyaknya himpunan fuzzy
N=round(R/K);N

#Menentukan nilai tengah himpunan fuzzy
u1=seq(nilai_min,nilai_min+K)
m1=median(u1);m1

u2=seq(nilai_min+K,nilai_min+(2*K))
m2=median(u2);m2

u3=seq(nilai_min+(2*K),nilai_min+(3*K))
m3=median(u3);m3

u4=seq(nilai_min+(3*K),nilai_min+(4*K))
m4=median(u4);m4

u5=seq(nilai_min+(4*K),nilai_min+(5*K))
m5=median(u5);m5

u6=seq(nilai_min+(5*K),nilai_min+(6*K))
m6=median(u6);m6

u7=seq(nilai_min+(6*K),nilai_min+(7*K))
m7=median(u7);m7

u8=seq(nilai_min+(7*K),nilai_min+(8*K))
m8=median(u8);m8

u9=seq(nilai_min+(8*K),nilai_min+(9*K))
m9=median(u9);m9

u10=seq(nilai_min+(9*K),nilai_min+(10*K))
m10=median(u10);m10

u11=seq(nilai_min+(10*K),nilai_min+(11*K))
m11=median(u11);m11

u12=seq(nilai_min+(11*K),nilai_min+(12*K))
m12=median(u12);m12

u13=seq(nilai_min+(12*K),nilai_min+(13*K))
m13=median(u13);m13

u14=seq(nilai_min+(13*K),nilai_min+(14*K))
m14=median(u14);m14

u15=seq(nilai_min+(14*K),nilai_min+(15*K))
m15=median(u15);m15

u16=seq(nilai_min+(15*K),nilai_min+(16*K))
m16=median(u16);m16

u17=seq(nilai_min+(16*K),nilai_min+(17*K))
m17=median(u17);m17

u18=seq(nilai_min+(17*K),nilai_min+(18*K))
m18=median(u18);m18

u19=seq(nilai_min+(18*K),nilai_min+(19*K))
m19=median(u19);m19

#Fuzzyfikasi data historis
n=length(data)
hasil=array(NA,dim=c(n))
for (i in 1:n){
  hasil[i]=if(data[i]>=2866 & data[i]<4766){print("A1")}
  else if(data[i]>=4766 & data[i]<6666){print("A2")}
  else if(data[i]>=6666 & data[i]<8566){print("A3")}
  else if(data[i]>=8566 & data[i]<10466){print("A4")}
  else if(data[i]>=10466 & data[i]<12366){print("A5")}
  else if(data[i]>=12366 & data[i]<14266){print("A6")}
  else if(data[i]>=14266 & data[i]<16166){print("A7")}
  else if(data[i]>=16166 & data[i]<18066){print("A8")}
  else if(data[i]>=18066 & data[i]<19966){print("A9")}
  else if(data[i]>=19966 & data[i]<21866){print("A10")}
  else if(data[i]>=21866 & data[i]<23766){print("A11")}
  else if(data[i]>=23766 & data[i]<25666){print("A12")}
  else if(data[i]>=25666 & data[i]<27566){print("A13")}
  else if(data[i]>=27566 & data[i]<29466){print("A14")}
  else if(data[i]>=29466 & data[i]<31366){print("A15")}
  else if(data[i]>=31366 & data[i]<33266){print("A16")}
  else if(data[i]>=33266 & data[i]<35166){print("A17")}
  else if(data[i]>=35166 & data[i]<37066){print("A18")}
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
        "Jan-22","Feb-22","Mar-22","Apr-22","Mei-22","Jun-22","Jul-22","Agust-22","Sept-22",
        "Okt-22","Nop-22","Des-22","Jan-23","Feb-23","Mar-23","Apr-23","Mei-23","Jun-23","Jul-23")

waktu=Bulan
current_state=cs[-68]
next_state=ns[-68]
Tabel_FLR=data.frame(waktu,data,fuzzifikasi,current_state,next_state)
Tabel_FLR

#Pembentukan FLRG
FLRG=Tabel_FLR[order(current_state),]
FLRG

#Defuzzyfikasi FLRG Orde 1
yA1=(2/4*m1)+(1/4*m2)+(1/4*m3);yA1

yA2=(1/3*m2)+(1/3*m3)+(1/3*m4);yA2

yA3=(1/8*m1)+(1/8*m2)+(4/8*m3)+(2/8*m4);yA3

yA4=(2/4*m3)+(1/4*m4)+(1/4*m9);yA4

yA5=m5;yA5

yA6=m6;yA6

yA7=m7;yA7

yA8=(1/9*m1)+(2/9*m8)+(1/9*m10)+(1/9*m11)+(3/9*m12)+(1/9*m15); yA8

yA9=(1/3*m8)+(1/3*m9)+(1/3*m11); yA9

yA10=(2/3*m8)+(1/3*m10);yA10
      
yA11=(1/4*m12)+(2/4*m13)+(1/4*m14);yA11
            
yA12=(2/8*m8)+(1/8*m10)+(1/8*m12)+(2/8*m13)+(1/8*m15)+(1/8*m17);yA12
            
yA13=(1/4*m9)+(2/4*m11)+(1/4*m12)+(1/4*m14);yA13
            
yA14=(1/3*m8)+(1/3*m12)+(1/3*m13); yA14
            
yA15=(1/6*m8)+(1/6*m11)+(1/6*m12)+(1/6*m14)+(1/6*m16)+(1/6*m18); yA15
            
yA16=(1/2*m16)+(1/2*m17); yA16
            
yA17=(2/3*m15)+(1/3*m17); yA17
            
yA18=(1/2*m15)+(1/2*m18);yA18
            
#Defuzzifikasi Data Historis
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
  
}

Peramalan_Lee=round(peramalan[-68])
Tabel_Akhir_Peramalan_Lee= data.frame(Tabel_FLR,Peramalan_Lee)
Tabel_Akhir_Peramalan_Lee

Peramalan_Lee_Mar2023=yA13
Peramalan_Lee_Mar2023

#MAPE
data_akhir=Tabel_Akhir_Peramalan_Lee[-1,]
D1=c(data_akhir$data)

y1=c(data_akhir$Peramalan_Lee)
n=length(D1)
error=round(abs(D1-y1)/D1,digits=3);error
jumlah_error=sum(error);jumlah_error
mape=round(jumlah_error/n*100,digits=3);mape


###Orde Dua####

##FLR
#Penentuan Current State 2 Orde 2
cs22=array(NA,dim=c(n))
for(i in 1:n){
  cs22[i+2]=fuzzifikasi[i]
  }
cs22
#Penentuan Current State 1 Orde 2
cs21=array(NA,dim=c(n))
for(i in 1:n){
  cs21[i+2]=fuzzifikasi[i+1]
}
cs21

#Penentuan Next State orde 2
ns2=array(NA,dim=c(n))
for(i in 1:n){
  ns2[i+2]=fuzzifikasi[i+2]
}
ns2

cs_orde22=cs22[-68:-69]
cs_orde21=cs21[-68:-69]
ns_orde2=ns2[-68:-69]
Tabel_FLR_Orde2=data.frame(waktu,data,fuzzifikasi,cs_orde22,cs_orde21,ns_orde2)
Tabel_FLR_Orde2

##FLRG
FLRG2=Tabel_FLR_Orde2[order(cs_orde22),]
FLRG2

#Defuzzyfikasi FLRG orde 2

yA1A1=(1/2*m1)+(1/2*m2);yA1A1

yA1A2= m3;yA1A2

yA1A3=m4;yA1A3

yA2A2=m4;yA2A2

yA2A3=m2;yA2A3

yA2A4=m3;yA2A4

yA3A1=m3;yA3A1

yA3A2=m2;yA3A2

yA3A3=(1/4*m1)+(2/4*m3)+(1/4*m4);yA3A3

yA3A4=(1/2*m3)+(1/2*m4);yA3A4

yA4A3=m3;yA4A3

yA4A4=m9;yA4A4

yA4A9=m8;yA4A9

yA8A1=m1;yA8A1

yA8A8=(1/2*m10)+(1/2*m12);yA8A8

yA8A10=m10;yA8A10

yA8A11=m12;yA8A11

yA8A12=(1/3*m8)+(1/3*m12)+(1/3*m17);yA8A12

yA8A15=m11;yA8A15

yA9A8=m15;yA9A8

yA9A9=m11;yA9A9

yA9A11=m13;yA9A11

yA10A8=(1/2*m1)+(1/2*m11);yA10A8

yA10A10=m8;yA10A10

yA11A12=m15;yA11A12

yA11A13=(1/2*m11)+(1/2*m12);yA11A13

yA11A14=m8;yA11A14

yA12A8=m8;yA12A8

yA12A10=m8;yA12A10

yA12A12=m13;yA12A12

yA12A13=m14;yA12A13

yA12A15=m12;yA12A15

yA12A17=m15;yA12A17

yA13A9=m9;yA13A9

yA13A11=m13;yA13A11

yA13A12=m8;yA13A12

yA13A14=m12;yA13A14

yA14A8=m12;yA14A8

yA14A12=m10;yA14A12

yA14A13=m9;yA14A13

yA15A8=m12;yA15A8

yA15A11=m14;yA15A11

yA15A12=m13;yA15A12

yA15A14=m13;yA15A14

yA15A16=m16;yA15A16

yA15A18=m18;yA15A18

yA16A16=m17;yA16A16

yA16A17=m17;yA16A17

yA17A15=(1/2*m14)+(1/2*m16);yA17A15

yA17A17=m15;yA17A17

yA18A15=m8;yA18A15

yA18A18=m15;yA18A18

#Defuzzifikasi Lee Orde 2 Data Historis
n=length(Tabel_FLR_Orde2$fuzzifikasi)
peramalan1=array(NA,dim=c(n))
for(i in 1:n){
  peramalan1[i+2]=if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A1"&Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A1"){print(yA1A1)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A1"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A2"){print(yA1A2)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A1"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A3"){print(yA1A3)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A2"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A2"){print(yA2A2)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A2"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A3"){print(yA2A3)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A2"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A4"){print(yA2A4)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A3"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A1"){print(yA3A1)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A3"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A2"){print(yA3A2)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A3"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A3"){print(yA3A3)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A3"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A4"){print(yA3A4)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A4"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A3"){print(yA4A3)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A4"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A4"){print(yA4A4)}  
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A4"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A9"){print(yA4A9)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A1"){print(yA8A1)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA8A8)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A10"){print(yA8A10)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A11"){print(yA8A11)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA8A12)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A8"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A15"){print(yA8A15)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A9"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA9A8)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A9"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A9"){print(yA9A9)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A9"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A11"){print(yA9A11)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A10"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA10A8)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A10"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A10"){print(yA10A10)} 
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A11"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA11A12)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A11"& 
          Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A13"){print(yA11A13)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A11"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A14"){print(yA11A14)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA12A8)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A10"){print(yA12A10)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA12A12)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A13"){print(yA12A13)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A15"){print(yA12A15)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A12"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A17"){print(yA12A17)}
  
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A13"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A9"){print(yA13A9)}
  
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A13"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A11"){print(yA13A11)}
  
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A13"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA13A12)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A13"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A14"){print(yA13A14)}
  
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A14"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA14A8)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A14"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA14A12)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A14"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A13"){print(yA14A13)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A8"){print(yA15A8)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A11"){print(yA15A11)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A12"){print(yA15A12)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A14"){print(yA15A14)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A16"){print(yA15A16)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A15"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A18"){print(yA15A18)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A16"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A16"){print(yA16A16)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A16"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A17"){print(yA16A17)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A17"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A15"){print(yA17A15)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A17"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A17"){print(yA17A17)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A18"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A15"){print(yA18A15)}
  else if(Tabel_FLR_Orde2$fuzzifikasi[i]=="A18"& 
            Tabel_FLR_Orde2$fuzzifikasi[i+1]=="A18"){print(yA18A18)}}

Peramalan_Lee_Orde2=data.frame(peramalan1)[-68:-69,]
Tabel_Akhir_Peramalan_Lee_Orde_2=data.frame(Tabel_FLR_Orde2,Peramalan_Lee_Orde2)
Tabel_Akhir_Peramalan_Lee_Orde_2
Peramalan_Lee2_Aug2023=yA12A13
Peramalan_Lee2_Aug2023

#MAPE FTS Lee Orde 2
data_akhir1=Tabel_Akhir_Peramalan_Lee_Orde_2[-1:-2,]
D2=c(data_akhir1$data)
y2=c(data_akhir1$Peramalan_Lee_Orde2)
n=length(D2)
error1=round(abs(D2-y2)/D2,digits=3)
error1
jumlah_error1=sum(error1)
jumlah_error1

mape2=round(jumlah_error1/n*100,digits=3)
mape2

###Orde Tiga####

##FLR Orde Tiga
#Penentuan Current State 3 Orde 3
cs33=array(NA,dim=c(n))
for(i in 1:n){
  cs33[i+3]=fuzzifikasi[i]
}
cs33

#Penentuan Current State 2 Orde 3
cs32=array(NA,dim=c(n))
for(i in 1:n){
  cs32[i+3]=fuzzifikasi[i+1]
}
cs32

#Penentuan Current State 1 Orde 3
cs31=array(NA,dim=c(n))
for(i in 1:n){
  cs31[i+3]=fuzzifikasi[i+2]
}
cs31

#Penentuan Next State orde 3
ns3=array(NA,dim=c(n))
for(i in 1:n){
  ns3[i+3]=fuzzifikasi[i+3]
}
ns3

cs_orde33=cs33[-68:-70]
cs_orde32=cs32[-68:-70]
cs_orde31=cs31[-68:-70]
ns_orde3=ns3[-68:-70]
Tabel_FLR_Orde3=data.frame(waktu,data,fuzzifikasi,cs_orde33,cs_orde32,cs_orde31,ns_orde3)
Tabel_FLR_Orde3

##FLRG
FLRG3=Tabel_FLR_Orde3[order(cs_orde33),]
FLRG3

#Defuzzyfikasi FLRG orde 3

yA1A1A1= m2;yA1A1A1
yA1A1A2= m3;yA1A1A2
yA1A2A3= m2;yA1A2A3
yA1A3A4= m4;yA1A3A4
yA2A2A4= m3;yA2A2A4
yA2A3A2= m2;yA2A3A2
yA2A4A3= m3;yA2A4A3
yA3A1A3= m4;yA3A1A3
yA3A2A2= m4;yA3A2A2
yA3A3A1= m3;yA3A3A1
yA3A3A3= ((1/2)*m1)+((1/2)*m4);yA3A3A3
yA3A3A4= m3;yA3A3A4
yA3A4A3= m3;yA3A4A3
yA3A4A4= m9;yA3A4A4
yA4A3A3= m3;yA4A3A3
yA4A4A9= m8;yA4A4A9
yA4A9A8= m15;yA4A9A8
yA8A1A1= m1;yA8A1A1
yA8A8A10= m10;yA8A8A10
yA8A8A12= m12;yA8A8A12
yA8A10A10= m8;yA8A10A10
yA8A11A12= m15;yA8A11A12
yA8A12A8= m8;yA8A12A8
yA8A12A12= m13;yA8A12A12
yA8A12A17= m15;yA8A12A17
yA8A15A11= m14;yA8A15A11
yA9A8A15= m11;yA9A8A15
yA9A9A11= m13;yA9A9A11
yA9A11A13= m11;yA9A11A13
yA10A8A1= m1;yA10A8A1
yA10A8A11= m12;yA10A8A11
yA10A10A8= m1;yA10A10A8
yA11A12A15= m12;yA11A12A15
yA11A13A11= m13;yA11A13A11
yA11A13A12= m8;yA11A13A12
yA11A14A8= m12;yA11A14A8
yA12A8A8=((1/2)*m10)+((1/2)*m12);yA12A8A8
yA12A10A8= m11;yA12A10A8
yA12A12A13= m14;yA12A12A13
yA12A13A14= m12;yA12A13A14
yA12A15A12= m13;yA12A15A12
yA12A17A15= m16;yA12A17A15
yA13A9A9= m11;yA13A9A9
yA13A11A13= m12;yA13A11A13
yA13A12A8= m8;yA13A12A8
yA13A14A12= m10;yA13A14A12
yA14A8A12= m8;yA14A8A12
yA14A12A10= m8;yA14A12A10
yA14A13A9= m9;yA14A13A9
yA15A8A12= m17;yA15A8A12
yA15A11A14= m8;yA15A11A14
yA15A14A13= m9;yA15A14A13
yA15A16A16= m17;yA15A16A16
yA15A18A18= m15;yA15A18A18
yA16A16A17= m17;yA16A16A17
yA16A17A17= m15;yA16A17A17
yA17A15A14= m13;yA17A15A14
yA17A15A16= m16;yA17A15A16
yA17A17A15= m14;yA17A17A15
yA18A15A8= m12;yA18A15A8
yA18A18A15= m8;yA18A18A15


#Defuzzifikasi Lee Orde 3 Data Historis(cek errorr disini)
n=length(Tabel_FLR_Orde3$fuzzifikasi)
peramalan3=array(NA,dim=c(n))
for(i in 1:n){
  peramalan3[i+3]=if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A1"&Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A1"&Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A1"){print(yA1A1A1)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A2"){print(yA1A1A2)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA1A2A3)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A4"){print(yA1A3A4)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A4"){print(yA2A2A4)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A2"){print(yA2A3A2)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA2A4A3)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA3A1A3)}  
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A2"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A2"){print(yA3A2A2)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A1"){print(yA3A3A1)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA3A3A3)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A4"){print(yA3A3A4)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA3A4A3)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A4"){print(yA3A4A4)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A3"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A3"){print(yA4A3A3)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A9"){print(yA4A4A9)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A4"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA4A9A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A1"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A1"){print(yA8A1A1)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A10"){print(yA8A8A10)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA8A8A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A10"){print(yA8A10A10)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA8A11A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA8A12A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA8A12A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A17"){print(yA8A12A17)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A11"){print(yA8A15A11)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A15"){print(yA9A8A15)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A11"){print(yA9A9A11)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A13"){print(yA9A11A13)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A1"){print(yA10A8A1)}

  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A11"){print(yA10A8A11)}
 
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA10A10A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A15"){print(yA11A12A15)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A11"){print(yA11A13A11)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA11A13A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA11A14A8)} 
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA12A8A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A10"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA12A10A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A13"){print(yA12A12A13)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A14"){print(yA12A13A14)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA12A15A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A15"){print(yA12A17A15)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A9"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A9"){print(yA13A9A9)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A13"){print(yA13A11A13)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA13A12A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA13A14A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA14A8A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A12"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A10"){print(yA14A12A10)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A13"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A9"){print(yA14A13A9)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A8"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A12"){print(yA15A8A12)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A11"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A14"){print(yA15A11A14)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A14"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A13"){print(yA15A14A13)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A16"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A16"){print(yA15A16A16)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A18"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A18"){print(yA15A18A18)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A16"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A16"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A17"){print(yA16A16A17)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A16"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A17"){print(yA16A17A17)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A14"){print(yA17A15A14)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A16"){print(yA17A15A16)}
 
   else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A17"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A15"){print(yA17A17A15)}
  
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A18"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A15"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A8"){print(yA18A15A8)}
  
  else if(Tabel_FLR_Orde3$fuzzifikasi[i]=="A18"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+1]=="A18"& 
          Tabel_FLR_Orde3$fuzzifikasi[i+2]=="A15"){print(yA18A18A15)}
  
} 

Peramalan_Lee_Orde3=data.frame(peramalan3)[-68:-70,]
Tabel_Akhir_Peramalan_Lee_Orde_3=data.frame(Tabel_FLR_Orde3,Peramalan_Lee_Orde3)
Tabel_Akhir_Peramalan_Lee_Orde_3
Peramalan_Lee3_Mar2023=yA15A12A13
Peramalan_Lee3_Mar2023

#MAPE FTS LEE Orde 3
data_akhir3=Tabel_Akhir_Peramalan_Lee_Orde_3[-1:-3,]
D3=c(data_akhir3$data)
y3=c(data_akhir3$Peramalan_Lee_Orde3)
n=length(D3)
error3=round(abs(D3-y3)/D3,digits=3);error3
jumlah_error3=sum(error3);jumlah_error3
mape3=round(jumlah_error3/n*100,digits=3);mape3




