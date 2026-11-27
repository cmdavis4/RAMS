!##############################################################################
Subroutine trunc_3d_vars (varn,nzp,nxp,nyp,a)

implicit none

character(len=32) :: varn
integer :: nzp,nxp,nyp
real :: a(nxp,nyp,nzp)
real :: t_mbudr,t_mbudc,t_mixr,t_numc,t_aeroc,t_pcpr,t_cnmhx

!Common rounding thresholds for reducing precision and 
!enabling better data compression in LITE files
t_mbudr = 1e9  ! kg/kg/timefreq
t_mbudc = 1e6  ! #/g/timefreq
t_cnmhx = 1e11 ! kg/kg
t_mixr  = 1e6  ! kg/kg
t_numc  = 1e2  ! #/kg
t_aeroc = 1e2  ! #/kg
t_pcpr  = 1e7  ! mm/sec

!Application of rounding based on native units of variables within
!model runtime (e.g. m/s, kg/kg, #/kg, K, etc)

!Precipitation rates in 3D
if(    trim(varn)=='PCPVR')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVP')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVS')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVA')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVG')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVH')then
a = anint(a*t_pcpr)/t_pcpr
elseif(trim(varn)=='PCPVD')then
a = anint(a*t_pcpr)/t_pcpr
!
!Dynamic and general thermodynamic variables
elseif(trim(varn)=='THETA')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='THP')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='UP')then
a = anint(a*1e2)/1e2
elseif(trim(varn)=='VP')then
a = anint(a*1e2)/1e2
elseif(trim(varn)=='WP')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='PP')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='PI')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='DN0')then
a = anint(a*1e3)/1e3
!
!Vapor and hydrometeor mixing ratio variables (kg/kg)
elseif(trim(varn)=='RTP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RV')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RCP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RRP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RPP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RSP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RAP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RGP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RHP')then
a = anint(a*t_mixr)/t_mixr
elseif(trim(varn)=='RDP')then
a = anint(a*t_mixr)/t_mixr
!
!Aerosol mass inside hydrometeors (kg/kg)
elseif(trim(varn)=='CNMCP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMRP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMPP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMSP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMAP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMGP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMHP')then
a = anint(a*t_cnmhx)/t_cnmhx
elseif(trim(varn)=='CNMDP')then
a = anint(a*t_cnmhx)/t_cnmhx
!
!Hydrometeor number concentrations (#/kg)
elseif(trim(varn)=='CCP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CRP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CPP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CSP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CAP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CGP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CHP')then
a = anint(a*t_numc)/t_numc
elseif(trim(varn)=='CDP')then
a = anint(a*t_numc)/t_numc
!
!Radiation variables
elseif(trim(varn)=='FTHRD')then
a = anint(a*1e5)/1e5
elseif(trim(varn)=='SWUP')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='SWDN')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='LWUP')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='LWDN')then
a = anint(a*1e3)/1e3
elseif(trim(varn)=='BEXT')then
a = anint(a*1e4)/1e4
!
!Aerosol number concentrations
elseif(trim(varn)=='CN1NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='CN2NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='CN3NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='MD1NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='MD2NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='ABC1NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='ABC2NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='SALT_FILM_NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='SALT_JET_NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='SALT_SPUM_NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='REGEN_AERO1_NP')then
a = anint(a*t_aeroc)/t_aeroc
elseif(trim(varn)=='REGEN_AERO2_NP')then
a = anint(a*t_aeroc)/t_aeroc
!
!Level-1 mass process rates
elseif(trim(varn)=='ACCNUCCLDR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCNUCCLDC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCNUCICER')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCNUCICEC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCVAPLIQ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPICE')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPLIQ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPICE')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELT2LIQTHERM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELT2RAINCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTVAP')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTCOLMELT')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCFREEZVAP')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCFREEZCOLMELT')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCFREEZICENUC')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCCLD2RAIN')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCCLD2DRIZ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCDRZ2RAIN')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMECLD')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMEDRZ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAIN')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCAGGRSELFPRIS')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCAGGRSELFSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCAGGRPSPRIS')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCAGGRPSSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRAINBREAKUP')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCCLDSIPHM')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCDRZSIPHM')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCRAINSHED')then
a = anint(a*t_mbudc)/t_mbudc
!
!WP & Temperature process rates
elseif(trim(varn)=='ACCLATHEATVAP')then
a = anint(a*1e5)/1e5
elseif(trim(varn)=='ACCLATHEATFRZ')then
a = anint(a*1e5)/1e5
elseif(trim(varn)=='LATHEATVAPR')then
a = anint(a*1e5)/1e5
elseif(trim(varn)=='LATHEATFRZR')then
a = anint(a*1e5)/1e5
elseif(trim(varn)=='WP_BUOY_THETA')then
a = anint(a*1e4)/1e4
elseif(trim(varn)=='WP_BUOY_COND')then
a = anint(a*1e4)/1e4
elseif(trim(varn)=='WP_ADVDIF')then
a = anint(a*1e4)/1e4
!
!Level-2 mass process rates
elseif(trim(varn)=='ACCINUCHOMR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCINUCHOMC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCINUCCONTR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCINUCCONTC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCINUCIFNR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCINUCIFNC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCINUCHAZR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCINUCHAZC')then
a = anint(a*t_mbudc)/t_mbudc
elseif(trim(varn)=='ACCVAPCLD')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPRAIN')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPPRIS')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPAGGR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPGRAU')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPHAIL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCVAPDRIZ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPCLD')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPRAIN')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPPRIS')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPAGGR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPGRAU')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPHAIL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCEVAPDRIZ')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTPRISTHM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTSNOWTHM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTAGGRTHM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTGRAUTHM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTHAILTHM')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTPRISCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTSNOWCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTAGGRCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTGRAUCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCMELTHAILCOL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMECLDSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMECLDAGGR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMECLDGRAU')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMECLDHAIL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMEDRZSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMEDRZAGGR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMEDRZGRAU')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMEDRZHAIL')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAINPRIS')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAINSNOW')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAINAGGR')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAINGRAU')then
a = anint(a*t_mbudr)/t_mbudr
elseif(trim(varn)=='ACCRIMERAINHAIL')then
a = anint(a*t_mbudr)/t_mbudr
endif

return
END SUBROUTINE trunc_3d_vars

!##############################################################################
Subroutine trunc_2d_vars (varn,nxp,nyp,a)

implicit none

character(len=32) :: varn
integer :: nxp,nyp
real :: a(nxp,nyp)
real :: t_accp,t_pcpr

!Common rounding thresholds for reducing precision and 
!enabling better data compression in LITE files
t_accp = 1e3
t_pcpr = 1e7
!Application of rounding based on native units of variables within
!model runtime (e.g. mm/sec, etc)

!Dynamic and general thermodynamic variables
if(    trim(varn)=='ACCPR'.or. &
       trim(varn)=='ACCPP'.or. &
       trim(varn)=='ACCPS'.or. &
       trim(varn)=='ACCPA'.or. &
       trim(varn)=='ACCPG'.or. &
       trim(varn)=='ACCPH'.or. &
       trim(varn)=='ACCPD')then
 a = anint(a*t_accp)/t_accp
elseif(trim(varn)=='PCPRR'.or. &
       trim(varn)=='PCPRP'.or. &
       trim(varn)=='PCPRS'.or. &
       trim(varn)=='PCPRA'.or. &
       trim(varn)=='PCPRG'.or. &
       trim(varn)=='PCPRH'.or. &
       trim(varn)=='PCPRD')then
 a = anint(a*t_pcpr)/t_pcpr
endif

return
END SUBROUTINE trunc_2d_vars

!##############################################################################
Subroutine rams_mm (indata,ni1,omin,omax)

implicit none

integer :: ni1
real :: indata(ni1),omin,omax
integer :: i

omax=indata(1)
omin=indata(1)
   do i=2,ni1
      omax=max(indata(i),omax)
      omin=min(indata(i),omin)
   enddo

return
END SUBROUTINE rams_mm

!##############################################################################
real Function walltime (wstart)

implicit none

real :: wstart
integer :: ii,ir

!Use lowercase "call" since this is a system call
call system_clock (count=ii,count_rate=ir)
walltime = float(ii)/float(ir) - wstart

return
END FUNCTION walltime

!##############################################################################
Subroutine rearrange (nzp,nxp,nyp,a,b)

implicit none

integer :: nzp,nxp,nyp
real :: a(nzp,nxp,nyp),b(nxp,nyp,nzp)
integer :: k,i,j

do i=1,nxp
   do j=1,nyp
      do k=1,nzp
         b(i,j,k)=a(k,i,j)
      enddo
   enddo
enddo

return
END SUBROUTINE rearrange

!##############################################################################
Subroutine unarrange (nzp,nxp,nyp,a,b)

implicit none

integer :: nzp,nxp,nyp
real :: a(nxp,nyp,nzp),b(nzp,nxp,nyp)
integer :: k,i,j

do i=1,nxp
   do j=1,nyp
      do k=1,nzp
         b(k,i,j)=a(i,j,k)
      enddo
   enddo
enddo

return
END SUBROUTINE unarrange

!##############################################################################
Subroutine rearrange_p (n2,n3,n4,n5,a,b)

implicit none

integer :: n2,n3,n4,n5
real :: a(n4,n2,n3,n5),b(n2,n3,n4,n5)
integer :: i,j,k,ip

do ip = 1,n5
   do k = 1,n4
      do j = 1,n3
         do i = 1,n2
            b(i,j,k,ip) = a(k,i,j,ip)
         enddo
      enddo
   enddo
enddo

return
END SUBROUTINE rearrange_p

!##############################################################################
Subroutine unarrange_p (n2,n3,n4,n5,a,b)

implicit none

integer :: n2,n3,n4,n5
real :: a(n2,n3,n4,n5),b(n4,n2,n3,n5)
integer :: i,j,k,ip

do ip = 1,n5
   do k = 1,n4
      do j = 1,n3
         do i = 1,n2
            b(k,i,j,ip) = a(i,j,k,ip)
         enddo
      enddo
   enddo
enddo

return
END SUBROUTINE unarrange_p

!##############################################################################
Subroutine makefnam (fname,prefix,tinc,iyr,imn,idy,itm,type,post,fmt)

! creates standard timestamped filename

implicit none

integer :: iyr,imn,idy,itm,oyr,omn,ody,otm,ib1,ib2
character(len=*) :: fname,prefix,post,fmt
character(len=1) :: type
real :: tinc
character(len=40) :: dstring

!   print*,iyr,imn,idy,itm,tinc
if(tinc == 0.) then
   oyr=iyr ; omn=imn ; ody=idy ; otm=itm
else
   CALL date_add_to (iyr,imn,idy,itm,tinc,'s',oyr,omn,ody,otm)
!   print*,oyr,omn,ody,otm
endif

write(dstring,100) '-',type,'-',oyr,'-',omn,'-',ody,'-',otm
100 format(3a1,i4.4,a1,i2.2,a1,i2.2,a1,i6.6)

ib1=len_trim(prefix)
fname=prefix(1:ib1)//dstring(1:20)
if (post(1:1) /= '$') then
   ib1=len_trim(fname)
   ib2=len_trim(post)
   fname=fname(1:ib1)//'-'//post(1:ib2)
endif
ib1=len_trim(fname)
fname=fname(1:ib1)//'.'//trim(fmt)

return
END SUBROUTINE makefnam

!##############################################################################
Subroutine rams_f_open (iunit,filenm,formt,stat,act,iclob)

! replaces old jclopen and jclget
! files are overwritten unless iclob (ICLOBBER) set to 1

use mem_grid, only:print_msg

implicit none

integer :: iunit,iclob
character(len=*) :: filenm,formt,stat,act
logical :: exans

!print*,'filenm,formt,stat1=',filenm,formt,stat

inquire(FILE=filenm,EXIST=exans)

if(exans.and.iclob.eq.0.and.  &
     (act(1:4).eq.'WRIT'.or.act(1:4).eq.'writ') .and. print_msg) then
   print*,'!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!'
   print*,'!!!   trying to open file name :'
   print*,'!!!       ',filenm
   print*,'!!!   but it already exists. run is ended.'
   print*,'!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!'
   stop 'rams_f_open - exists'
endif

!print*,'filenm,formt,stat2=',filenm(1:len_trim(filenm)),formt,stat
open(iunit,STATUS=stat,FILE=trim(filenm),FORM=formt)
if(print_msg) print*,'F_open - ',trim(filenm)

return
END SUBROUTINE rams_f_open
