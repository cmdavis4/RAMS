!##############################################################################
Subroutine micro ()

use mem_basic
use mem_micro
use mem_grid
use mem_radiate
use mem_leaf
use node_mod
use rrad3
use micphys
use io_params

implicit none

integer :: ngr,lhcat,i,j,k
integer, dimension(11)  :: k1,k2,k3
integer, save :: ncall = 0
integer, save, dimension(maxgrds) :: ncallg
integer, save, dimension(16)  :: lcat0
real :: dtlti,sumtotal,sumcheck
data ncallg/maxgrds*0/
data lcat0 /1,2,3,4,5,6,7,3,3,3,3,4,4,4,4,8/

if (level .ne. 3) return

!******************************************************************************
! INITIALIZE MICROPHYSICS LOOKUP TABLES AND VARIABLES AT START ONLY
!******************************************************************************
!Run non-grid-dependent initialization at model startup for first timestep
if(ncall == 0) then
   ncall = 1
   !Initialize many microphysics parameters and lookup tables
   CALL micinit ()
   CALL setupF94 ()
   CALL make_autotab ()
   CALL haznuc ()
   CALL tabmelt ()
   CALL tabhab ()
   !Initialize several hydrometeor specific mass and fall speed coefficients
   do lhcat = 1,nhcat
      ch3(lhcat) = pwvt(lhcat) * pwmasi(lhcat)
      cdp1(lhcat) = pwmasi(lhcat) * (1.5 + .5 * pwvt(lhcat))
      pwvtmasi(lhcat) = pwvt(lhcat) * pwmasi(lhcat)
   enddo
endif

!Run grid-dependent initialization at model start for parent and nested grids
if(ncallg(ngrid) == 0) then
   ncallg(ngrid) = 1
   !Let user know when sedimentation tables are being created
   if(iprntstmt>=1 .and. print_msg) &
       print*,'Start Making Sedimentation Tables On (ngrid,dt):',ngrid,dtlt
   !Make grid-dependent sedimentation lookup table for quasi-bin implementation
   if(isedim==0) &
    CALL mksedim_tab (mzp,ngrid,zm,dzt  &
        ,pcp_tab(ngrid)%pcpfillc(1,1,1,1,1,1)  &
        ,pcp_tab(ngrid)%pcpfillr(1,1,1,1,1,1)  &
        ,pcp_tab(ngrid)%sfcpcp(1,1,1,1,1)      &
        ,pcp_tab(ngrid)%allpcp(1,1,1,1,1)      &
        ,dtlt)
   !Make grid-dependent sedimentation lookup table for true bin implementation
   if(isedim==1) &
    CALL mksedim_tab_trubin (mzp,zm,dzt  &
        ,pcp_tab(ngrid)%pcpfillc(1,1,1,1,1,1)  &
        ,pcp_tab(ngrid)%pcpfillr(1,1,1,1,1,1)  &
        ,pcp_tab(ngrid)%sfcpcp(1,1,1,1,1)      &
        ,pcp_tab(ngrid)%allpcp(1,1,1,1,1)      &
        ,dtlt)
   !Let user know when sedimentation tables finished being created
   if(iprntstmt>=1 .and. print_msg) &
       print*,'Done  Making Sedimentation Tables On (ngrid,dt):',ngrid,dtlt
   !Make some sedimentation variable for each hydrometeor category
   do lhcat = 1,nhcat
     if(isedim==0) &
       ch2(lhcat,ngrid) = float(nembfall-1) &
                      / log10(dispemb1(lhcat,ngrid) / dispemb0(lhcat,ngrid))
     if(isedim==1) &
       ch2(lhcat,ngrid) = float(nembfall-1) &
                      / log10(1.*emb1(lcat0(lhcat))/emb0(lcat0(lhcat)))
   enddo
   !Make lookup table for homogeneous freezing that is grid and time dependent
   CALL homfrzcl (dtlt,ngrid)
endif

!Get time-step dependent coefficients for current grid-nest and get initial
! mean mass if jnmb==2 (fixed diameter), and get jhcat arrays, and set some 
! initial arrays for vapor deposition.
CALL each_call (mzp,dtlt)
!Set inverse timestep to use as multiplier and avoid division by timestep
dtlti = 1. / dtlt

!******************************************************************************
! RUN THE MICROPHYSICS WITH IMBEDDED call TO HARRINGTON RADIATION
!******************************************************************************
!Going forth, ngr is used as abbreviation for ngrid
ngr = ngrid

!Zero out the radiative heating rate "fthrd" if this this a radiation timestep
!and if running Harrington Radiation as called below with microphysics loop.
! GRL 2024-08-28 Note that we are not zeroing out fthrd, fthrdlw, fthrdsw for
! SW/LWtype=5 (RTE), but this should be okay because these are zeroed 
! out and calculated different in radcalc5
if (iswrtyp .eq. 3 .or. ilwrtyp .eq. 3 .or. iswrtyp .eq. 4 .or. ilwrtyp .eq. 4) then
  if (mod(time + .001,radfrq) .lt. dtlt .or. time .lt. .001) then
    CALL azero (mzp*mxp*myp,radiate_g(ngrid)%fthrd(1,1,1))
    CALL azero (mzp*mxp*myp,radiate_g(ngrid)%fthrdlw(1,1,1))
    CALL azero (mzp*mxp*myp,radiate_g(ngrid)%fthrdsw(1,1,1))
  endif
endif

!Loop through domain or parallel sub-domain
do j = ja,jz
   do i = ia,iz
      !Do micro flag check and copy global variabes to local variables
      CALL range_check (mzp,k1,k2,k3,i,j,frqstate(ngr),ngr,dtlt,time,micro_g(ngr))
      !Run the microphysics and Harrington radiation code 
      CALL mcphys (mzp,k1,k2,k3,i,j,ngr,maxnzp   &
         ,dtlt,dtlti,time,zm                     &
         ,zt,radiate_g(ngr)                      &
         ,basic_g(ngr)%up      (1,i,j)           &
         ,basic_g(ngr)%vp      (1,i,j)           &
         ,basic_g(ngr)%thp     (1,i,j)           &
         ,basic_g(ngr)%theta   (1,i,j)           &
         ,basic_g(ngr)%rtp     (1,i,j)           &
         ,basic_g(ngr)%rv      (1,i,j)           &
         ,basic_g(ngr)%wp      (1,i,j)           &
         ,grid_g(ngr)%rtgt     (i,j)             &
         ,micro_g(ngr)%pcpg    (i,j)             &
         ,micro_g(ngr)%qpcpg   (i,j)             &
         ,micro_g(ngr)%dpcpg   (i,j)             &
         ,pcp_tab(ngr)%pcpfillc(1,1,1,1,1,1)     &
         ,pcp_tab(ngr)%pcpfillr(1,1,1,1,1,1)     &
         ,pcp_tab(ngr)%sfcpcp  (1,1,1,1,1)       &
         ,pcp_tab(ngr)%allpcp  (1,1,1,1,1)       &
         ,grid_g(ngr)%glat     (i,j)             &
         ,grid_g(ngr)%topt     (i,j)             &
         ,basic_g(ngr)%dn0     (1,i,j)           &
         ,basic_g(ngr)%pi0     (1,i,j)           &
         ,basic_g(ngr)%pp      (1,i,j)           &
         ,leaf_g(ngr)%leaf_class(i,j,1:npatch)   &
         ,leaf_g(ngr)%patch_area(i,j,1:npatch)   &
         ,npatch                                 &
         !LEAF Variables needed for aerosol deposition
         ,leaf_g(ngr)%ustar(i,j,1:npatch)        &
         ,leaf_g(ngr)%patch_rought(i,j,1:npatch)  &
         ,imonth1                                &
         )
      !Copy local variables back to global variables
      CALL copyback (mzp,k2,k3,i,j,micro_g(ngr))
      !Audit test harness: add this column's stage changes to the diagnostics
      CALL cons_copyback (i,j,micro_g(ngr))
      !Quick way to view total accum precip
      !Good for testing in SEQUENTIAL mode - not for testing in PARALLEL
      sumcheck=0
      if(sumcheck==1)then
       if(i==ia.and.j==ja)sumtotal=0.0
       if(idriz>0)  sumtotal=sumtotal + micro_g(ngr)%accpd(i,j)
       if(irain>0)  sumtotal=sumtotal + micro_g(ngr)%accpr(i,j)
       if(ipris>0)  sumtotal=sumtotal + micro_g(ngr)%accpp(i,j)
       if(isnow>0)  sumtotal=sumtotal + micro_g(ngr)%accps(i,j)
       if(iaggr>0)  sumtotal=sumtotal + micro_g(ngr)%accpa(i,j)
       if(igraup>0) sumtotal=sumtotal + micro_g(ngr)%accpg(i,j)
       if(ihail>0)  sumtotal=sumtotal + micro_g(ngr)%accph(i,j)
       if(i==iz.and.j==jz)print*,"Grid total precip:",sumtotal
      endif
      !Write some output as need for testing and troubleshooting
      !if(i+mi0(ngr)==12 .and. j+mj0(ngr)==14) then
      ! do k=14,mzp,1
      !  print'(5i4,1f10.1,2X1f20.10)',k,i,ia,j,ja,time &
      !   ,micro_g(ngr)%q7(k,i,j)
      ! enddo
      !endif
   enddo
enddo

return
END SUBROUTINE micro

!##############################################################################
Subroutine mcphys (m1,k1,k2,k3,i,j,ngr,maxnzp          &
   ,dtlt,dtlti,time,zm,zt                              &
   ,radiate                                            &
   ,uup,vvp,thp,theta,rtp,rv,wp                        &
   ,rtgt,pcpg,qpcpg,dpcpg                              &
   ,pcpfillc,pcpfillr,sfcpcp,allpcp                    &
   ,glat,topt                                          &
   ,dn0                                                &
   ,pi0,pp                                             &
   !LEAF Variables needed for aerosol deposition onto surface
   ,lclass,parea,npatch                                &
   ,ustar,prough,imonthx                               &
   )

use mem_radiate
use rconstants
use rrad3
use micphys

implicit none

type (radiate_vars) :: radiate

integer :: i,j,k,lcat,jcat,icv,icx,mc1,mc2,mc3,mc4,m1  &
          ,ngr  &
          ,maxnzp,mcat  &
          ,k1cnuc,k2cnuc,k1dnuc,k2dnuc,k1pnuc,k2pnuc,lhcat,lcatact  &
          ,frzrain_cat,k1frzrain,k2frzrain

real,    dimension(8)   :: dpcp0
integer, dimension(8)   :: mcats,mivap,mix02
integer, dimension(9,4) :: mcat1
integer, dimension(8,2) :: mcat2,mcat22
integer, dimension(4)   :: mcat33
integer, dimension(11)  :: k1,k2,k3
real                    :: dtlt,dtlti,time
real                    :: rtgt,pcpg,qpcpg,dpcpg
real, dimension(m1)     :: zm,thp,theta,rtp,rv,wp,uup,vvp
real, dimension(m1)     :: dn0
real, dimension(m1)     :: pi0,pp

! Variables needed for Harrington radiation scheme
real                    :: glat,topt
real, dimension(m1)     :: zt

! Variables needed for hydrometeor sedimentation
real, dimension(m1,maxkfall,nembfall,nhcat,ndensrtgt,nband)::pcpfillc,pcpfillr
real, dimension(maxkfall,nembfall,nhcat,ndensrtgt,nband)::sfcpcp
real, dimension(m1,nembfall,nhcat,ndensrtgt,nband)::allpcp

! LEAF Variables needed for aerosol surface deposition
integer :: npatch
integer :: imonthx
real, dimension(npatch) :: lclass,parea
real, dimension(npatch) :: ustar,prough

! (mcats) is for rain, agg, graupel, hail self-collection (cols)
data mcats /0,3,0,0,6,7,10,0/     ! (effxy) number for coll efficiency
! (mcat1) is for ice-ice interactions (col1)
data mcat1 /3,3,3,4,4,4,5,5,6  &  ! 1st variable to interact
           ,5,6,7,5,6,7,6,7,7  &  ! 2nd variable to interact
           ,5,6,7,5,6,7,6,7,7  &  ! transfer variable for (r) & (q)
           ,4,7,8,5,7,8,7,8,8/    ! (effxy) number for coll efficiency
! (mcat2) is for cloud_1 - ice interactions (col2)
data mcat2 /0,0,0,6,6,7,7,0  &
           ,0,0,0,2,2,9,9,0/
! (mcat22) is for cloud_2 - ice interactions (col2)
data mcat22 /0,0,0,6,6,7,7,0  &
            ,0,0,0,11,11,12,12,0/
! (mcat33) is for pristine, snow self-collection (col3344)
data mcat33 /0,0,4,5/  ! (effxy) number for coll efficiency
! Order of vapor flux calculation
data mivap /1,8,3,4,5,2,6,7/
! Order of melting calculation and transfer
! though Cloud and Drizzle not considered
data mix02 /3,1,8,4,5,6,7,2/
! Multiplier in (sedim)
data dpcp0 /.001,.001,.010,.010,.010,.003,.001,.001/
save

!Output some data for diagnostic purposes
!if(i==4)then
! do k=2,38
! print*,'ice_start',k,(theta(k) * (pi0(k)+pp(k)) / 1004.) - 273.16 &
!   ,rx(k,3)+rx(k,4),(cx(k,3)+cx(k,4))*dn0(k)/1000.
! enddo
!endif

! Compute pressure, temperature, and moisture for vapor diffusion
 CALL thrmstr (m1,k1,k2,thp(1),theta(1),rtp(1),rv(1) &
              ,pp(1),pi0(1)                          &
              )

! Compute vapor diffusion terms
 CALL each_column (m1,k1,k2,rv(1),dn0(1))

! Audit test harness: column weights, and no stage changes yet in this column
 CALL cons_column_weights (m1,dn0(1),rtgt,zm)
 cons_dw(1:ncons) = 0.d0
 cons_dn(1:ncons) = 0.d0
 CALL cons_stage_start (m1,rv(1),.true.)

! Diagnose hydrometeor mean mass emb, and if necessary, number concentration.
do lcat = 1,8
   if (jnmb(lcat) .ge. 1) then
      CALL enemb (m1,k1,k2,lcat,dn0(1))
   endif
enddo

! Audit test harness: end of the mean-mass diagnosis stage
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_mean)

! Evaluate radiative heating rates if using Harrington radiation scheme
if (mod(time + .001,radfrq) .lt. dtlt .or. time .lt. .001) then
   if (iswrtyp .eq. 3 .or. ilwrtyp .eq. 3) then
      !Saleeby(2008): Change passing of 7 to 8 if adding drizzle mode
      ! and modify locations in radcalc3 and radcomp3 to match
      CALL radcalc3 (m1,i,j,ngr,maxnzp,7,isndrad,iswrtyp,ilwrtyp,zm,zt &
         ,glat,rtgt,topt,rv(1)    &
         ,radiate%albedt (i,j)    &
         ,radiate%cosz   (i,j)    &
         ,radiate%rlongup(i,j)    &
         ,radiate%rlontop(i,j)    &
         ,radiate%rshort (i,j)    &
         ,radiate%rlong  (i,j)    &
         ,radiate%aodt   (i,j)    &
         ,radiate%fthrd(1,i,j)    &
         ,radiate%fthrdlw(1,i,j)    &
         ,radiate%fthrdsw(1,i,j)    & !GRL 2024-03-22 added lw and sw heating rates
         ,radiate%bext (1,i,j)    &
         ,radiate%swup (1,i,j)    &
         ,radiate%swdn (1,i,j)    &
         ,radiate%lwup (1,i,j)    &
         ,radiate%lwdn (1,i,j)    &
         ,dn0(1)                  &
         )
   elseif (iswrtyp .eq. 4 .or. ilwrtyp .eq. 4) then
      CALL radcalc4 (m1,maxnzp,7,isndrad,iswrtyp,ilwrtyp  &
         ,glat,rtgt,topt  &
         ,radiate%albedt  (i,j) ,radiate%cosz  (i,j)  &
         ,radiate%rlongup (i,j), radiate%rlontop(i,j) &
         ,radiate%rshort(i,j)  ,radiate%rlong   (i,j)  &
         ,zm,zt,rv(1),dn0(1),pi0(1),pp(1),radiate%fthrd(1,i,j),i,j,ngr &
         ,radiate%bext(1,i,j),radiate%swup(1,i,j),radiate%swdn(1,i,j) &
         ,radiate%lwup(1,i,j),radiate%lwdn(1,i,j))
   elseif (iswrtyp .eq. 5 .or. ilwrtyp .eq. 5) then
      CALL radcalc5 (m1,maxnzp,isndrad,iswrtyp,ilwrtyp  &
         ,glat,rtgt,topt  &
         ,radiate%albedt  (i,j) ,radiate%cosz  (i,j)  &
         ,radiate%rlongup (i,j) ,radiate%rlontop(i,j)    &
         ,radiate%rshort(i,j) ,radiate%rlong   (i,j) &
         ,radiate%aodt  (i,j)  &
         ,zm,zt,rv(1),dn0(1),pi0(1),pp(1),radiate%fthrd(1,i,j) &
         ,radiate%fthrdlw(1,i,j),radiate%fthrdsw(1,i,j),i,j,ngr & !GRL 2024-03-22 added lw and sw heating rates
         ,radiate%bext(1,i,j),radiate%swup(1,i,j),radiate%swdn(1,i,j) &
         ,radiate%lwup(1,i,j),radiate%lwdn(1,i,j))
   endif
endif

! Audit test harness: start of the vapor-diffusion stage
 CALL cons_stage_start (m1,rv(1),.true.)

! Save rx and qx before vapor diffusion.
rx_lhr = rx
qx_lhr = qx

! Pre-compute variables for vapor diffusion
do lcat = 1,8
   if (jnmb(lcat) .ge. 1) then
      CALL diffprep (m1,lcat,k1(lcat),k2(lcat),rv(1),dn0(1))
   endif
enddo

! Pre-compute variables for vapor diffusion
 CALL vapdiff (m1,k1(11),k2(11),rv(1))

! Calculate vapor flux in order of species given by (mivap)
do icv = 1,8
   lcat = mivap(icv)
   if (jnmb(lcat) .ge. 1) then
      CALL vapflux (m1,lcat,k1(lcat),k2(lcat),rv(1),i,j)
   endif
enddo

! Update temperature and moisture following vapor growth
 CALL newtemp (m1,k1(11),k2(11),rv(1),theta(1))

! Computed updated mean mass and weights for collision lookup tables
do lcat = 1,8
   if (jnmb(lcat) .ge. 1) then
      CALL enemb (m1,k1,k2,lcat,dn0(1))
      CALL getict (k1(lcat),k2(lcat),lcat)
   endif
enddo

! Add call to update LHR theta after vapor diffusion
 CALL calc_lhr_vap (k1,k2)

! Audit test harness: end of vapor diffusion, start of collisions
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_vapor)
 CALL cons_stage_start (m1,rv(1),.true.)

! Auto-accretion considered only for rain
if (jnmb(2) .ge. 1) then
   CALL auto_accret (m1,k1(1),k2(1),k1(8),k2(8),dn0(1),dtlt,i,j)
endif

! Binned riming of cloud species by the ice species
if(irime==1)then
 do jcat = 1,8,7
 do lcat = 4,7
  if (jnmb(jcat) .ge. 1 .and. jnmb(lcat) .ge. 1) then
   CALL auto_accret_ice (m1,jcat,lcat,k1(jcat),k2(jcat),dn0(1),dtlt)
  endif
 enddo
 enddo
endif

! Calculate collision/coalescence efficiencies before collection routines
 CALL effxy (m1,k1,k2)

! Self collection of rain, aggregates, graupel, hail:  number change only
do lcat = 2,7
   if (lcat .eq. 3 .or. lcat .eq. 4) go to 29
   mc1 = mcats(lcat)
   if (jnmb(lcat) >= 5) then
      CALL cols (lcat,mc1,k1(lcat),k2(lcat))
   endif
29 continue
enddo

! Self collection of pristine ice, snow (transfers to aggregates)
do lcat = 3,4
   mc1 = mcat33(lcat)
   if (jnmb(lcat) .ge. 1 .and. jnmb(5) .ge. 1) then
      CALL col3344 (lcat,5,mc1,k1(lcat),k2(lcat))
   endif
enddo

! Collection between pristine ice and snow
if (jnmb(5) .ge. 1) then
    CALL col3443 (3,4,5,max(k1(3),k1(4)),min(k2(3),k2(4)))
endif

! Ice-ice collisions
do icx = 1,9
   mc1 = mcat1(icx,1)
   mc2 = mcat1(icx,2)
   mc3 = mcat1(icx,3)
   mc4 = mcat1(icx,4)
   if (jnmb(mc1) .ge. 1 .and. jnmb(mc3) .ge. 1) then
      CALL col1 (mc1,mc2,mc3,mc4,max(k1(mc1),k1(mc2))  &
                ,min(k2(mc1),k2(mc2)))
   endif
enddo

! Ice-cloud collisions
if(irime==0) then
do jcat = 1,8,7
 do lcat = 4,7
   if(jcat==1)then
     mc1=mcat2(lcat,1)
     mc2=mcat2(lcat,2)
   endif
   if(jcat==8)then
     mc1=mcat22(lcat,1)
     mc2=mcat22(lcat,2)
   endif
   if (jnmb(jcat) .ge. 1 .and. jnmb(lcat).ge.1 .and. jnmb(mc1).ge.1) then
      CALL col2 (m1,jcat,lcat,mc1,mc2 &
    ,max(k1(jcat),k1(lcat)),min(k2(jcat),k2(lcat)),dn0(1),dtlt)
   endif
 enddo
enddo
endif

! Ice-rain collisions
do lcat = 3,7
   if (jnmb(2) .ge. 1 .and. jnmb(lcat) .ge. 1 .and. jnmb(7) .ge. 1) then
      CALL col3 (m1,2,lcat,max(k1(2),k1(lcat)),min(k2(2),k2(lcat)),dn0(1))
   endif
enddo

! Save rx and qx before collisions and melting...
! (colxfers is where mixing ratio is changed after collisions)
rx_lhr = rx
qx_lhr = qx

! Make hydrometeor transfers due to collision-coalescence
 CALL colxfers (m1,k1,k2,scrmic1,scrmic2)

! Audit test harness: end of collisions, start of melting and transfers
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_coll)
 CALL cons_stage_start (m1,rv(1),.true.)

! Pristine ice to snow transfer done after collision-coalescence to
! avoid any mass/number adjustments that impact cloud-ice number
if (jnmb(4) .ge. 1) then
   CALL psxfer (k1(3),k2(3),k1(4),k2(4),i,j)
endif

! Calcs r,q,c for each category considering melting processes
! in the order of pristine,cloud,drizzle,snow,agg,graupel,hail,rain
! though nothing done for cloud or drizzle in (x02) routine
do mcat = 1,8
   lcat = mix02(mcat)
   if (jnmb(lcat) .ge. 1) then
      CALL x02 (m1,k1,k2,lcat,dn0(1))
   endif
enddo

! Add call to update LHR theta after collisions and melting
 CALL calc_lhr_collmelt (m1)

! Audit test harness: end of melting, start of cloud nucleation
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_melt)
 CALL cons_stage_start (m1,rv(1),.true.)

! Save rx and qx before cloud nucleation...
rx_lhr = rx
qx_lhr = qx

! Calcs cloud mix ratio and concentration for cloud nucleation from CCN
if (jnmb(1) .ge. 1) then
   CALL cldnuc (m1,k1cnuc,k2cnuc,k1dnuc,k2dnuc,rv(1),wp(1),i,j,dn0(1))
endif

! Finds bottom and top layer of cloud water
if(jnmb(1) .ge. 1) then
 k1(1) = min(k1(1),k1cnuc)
 k2(1) = max(k2(1),k2cnuc)
 k3(1) = max(k2(1),k3(1))
endif

! Finds bottom and top layer of drizzle water
if(jnmb(8) .ge. 1) then
 k1(8) = min(k1(8),k1dnuc)
 k2(8) = max(k2(8),k2dnuc)
 k3(8) = max(k2(8),k3(8))
endif

! Keeps cloud and drizzle mass and number in bounds
if (jnmb(1) .ge. 3) CALL enemb (m1,k1,k2,1,dn0(1))
if (jnmb(8) .ge. 3) CALL enemb (m1,k1,k2,8,dn0(1))

! Add call to update LHR theta after cloud nucleation...
 CALL calc_lhr_cldnuc (k1,k2)

! Audit test harness: end of cloud nucleation, start of ice nucleation
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_cldnuc)
 CALL cons_stage_start (m1,rv(1),.true.)

! Save rx and qx before ice nucleation.
rx_lhr = rx
qx_lhr = qx

! No raindrops freeze unless icenuc says so
frzrain_cat = 0
k1frzrain = m1
k2frzrain = 1

! Ice nucleation
if (jnmb(3) .ge. 1 .and. iifn .lt. 4) then
   CALL icenuc (m1,k1(1),k2(1),k1(8),k2(8),k1pnuc,k2pnuc  &
   ,frzrain_cat,k1frzrain,k2frzrain,ngr,rv(1)  &
   ,dn0(1),dtlt,i,j)
elseif (iifn .eq. 4) then
   CALL snownuc(m1,k1pnuc,k2pnuc,ngr,rv(1),dn0(1),dtlt,i,j)
endif

!Output some data for diagnostic purposes
!if(i==4)then
! do k=2,38
! print*,'ice_nuc',k,(theta(k) * (pi0(k)+pp(k)) / 1004.) - 273.16 &
!   ,rx(k,3)+rx(k,4),(cx(k,3)+cx(k,4))*dn0(k)/1000.
! enddo
!endif

! Finds bottom and top later of pristine ice
if (jnmb(3) .ge. 1) then
 k1(3) = min(k1(3),k1pnuc)
 k2(3) = max(k2(3),k2pnuc)
 k3(3) = max(k2(3),k3(3))
endif

! Extend the graupel or hail layer to levels where raindrops froze,
! then keep that category's mass and number in bounds
if (frzrain_cat > 0 .and. k2frzrain >= k1frzrain) then
 k1(frzrain_cat) = min(k1(frzrain_cat),k1frzrain)
 k2(frzrain_cat) = max(k2(frzrain_cat),k2frzrain)
 k3(frzrain_cat) = max(k2(frzrain_cat),k3(frzrain_cat))
 if (jnmb(frzrain_cat) .ge. 3) CALL enemb (m1,k1,k2,frzrain_cat,dn0(1))
endif

! Keeps pristine, cloud, and drizzle mass and number in bounds
if (jnmb(3) .ge. 3) CALL enemb (m1,k1,k2,3,dn0(1))
if (jnmb(1) .ge. 3) CALL enemb (m1,k1,k2,1,dn0(1))
if (jnmb(8) .ge. 3) CALL enemb (m1,k1,k2,8,dn0(1))

!if(i==4)then
! do k=2,38
! print*,'ice_presed',k,(theta(k) * (pi0(k)+pp(k)) / 1004.) - 273.16 &
!   ,rx(k,3)+rx(k,4),(cx(k,3)+cx(k,4))*dn0(k)/1000.
! enddo
!endif


! Update latent heating budgets after ice nucleation
 CALL calc_lhr_icenuc (k1,k2)

! Audit test harness: end of the ice-nucleation stage
 CALL cons_stage_end (m1,rv(1),.true.,0.,icons_icenuc)

! Zero out precip arrays that feed into land surface and soil
pcpg  = 0.
qpcpg = 0.
dpcpg = 0.

! tairc is used here to accumulate changes to thp from sedim
do k = 2,m1
   tairc(k) = 0.
enddo

! Compute hydrometeor specific coefficient that goes into sedimentation
do lhcat = 1,nhcat
   ch1(lhcat) = dtlt * cfvt(lhcat) / rtgt
enddo

! Audit test harness: start of sedimentation, measured with total water
 CALL cons_stage_start (m1,rtp(1),.false.)

! Hydrometeor Sedimentation
do lcat = 1,8
   if (jnmb(lcat) .ge. 1) then
     if(isedim==0) &
      CALL sedim (m1,lcat,ngr  &
         ,k1(lcat),k2(lcat)  &
         ,rtp(1),thp(1),theta(1),dn0(1),dpcp0(lcat)  &
         ,pcpg,qpcpg,dpcpg,dtlti,scrmic1,scrmic2,scrmic3  &
         ,pcpfillc,pcpfillr,sfcpcp,allpcp,rtgt)
     if(isedim==1) &
      CALL sedim_trubin (m1,lcat,ngr  &
         ,k1(lcat),k2(lcat)  &
         ,rtp(1),thp(1),theta(1),dn0(1),dpcp0(lcat)  &
         ,pcpg,qpcpg,dpcpg,dtlti,scrmic1,scrmic2,scrmic3  &
         ,pcpfillc,pcpfillr,sfcpcp,allpcp,rtgt)
   endif
enddo

! Audit test harness: end of sedimentation; surface precipitation pcpg
! (kg/m2) left the column
 CALL cons_stage_end (m1,rtp(1),.false.,pcpg,icons_sedim)

! Update theta-il after microphysics is run
do k = 2,m1
   thp(k) = thp(k) + tairc(k)
enddo

! Dust and sea-salt dry and wet deposition driver
! applied after sedimentation for computation of precip rate
if(iaerodep==1) &
 CALL deposition_driver (i,j,m1,zm,rtgt               &
    ,rv(1),theta(1),uup(1),vvp(1)                     &
    ,dn0(1)                                           &
    ,pi0(1),pp(1)                                     &
    ,lclass(1),parea(1)                               &
    ,ustar(1),prough(1),imonthx                       &
    )

!Output some data for diagnostic purposes
!if(i==4)then
! do k=2,38
! print*,'ice_last',k,(theta(k) * (pi0(k)+pp(k)) / 1004.) - 273.16 &
!   ,rx(k,3)+rx(k,4),(cx(k,3)+cx(k,4))*dn0(k)/1000.
! enddo
!endif

return
END SUBROUTINE mcphys

!##############################################################################
Subroutine copyback (m1,k2,k3,i,j,micro)

use mem_micro
use micphys
use mem_grid, only:dtlt

implicit none

type (micro_vars) :: micro

integer, dimension(11)  :: k2,k3
integer :: m1,i,j,dtop,lcat

!Set drizzle top for 1 or 2 moment
if (jnmb(8) >= 1) then
   if(jnmb(8) >= 5) then
      dtop=k3(8)
   else
      dtop=k2(11)
   endif
endif

!Note that "cifnp" does not need a copyback since the IN concentration
!is not changed by microphysics when used.

!Copyback AEROSOLS
if (iaerosol >= 1) then
   CALL ae1kmic (2,m1-1,micro%cn1np(1,i,j),aerocon(1,1))
   CALL ae1kmic (2,m1-1,micro%cn1mp(1,i,j),aeromas(1,1))
endif
if (iaerosol >= 2) then
   CALL ae1kmic (2,m1-1,micro%cn2np(1,i,j),aerocon(1,2))
   CALL ae1kmic (2,m1-1,micro%cn2mp(1,i,j),aeromas(1,2))
endif
if (iaerosol >= 3) then
   CALL ae1kmic (2,m1-1,micro%cn3np(1,i,j),aerocon(1,3))
   CALL ae1kmic (2,m1-1,micro%cn3mp(1,i,j),aeromas(1,3))
endif
if (idust > 0) then
   CALL ae1kmic (2,m1-1,micro%md1np(1,i,j),aerocon(1,4))
   CALL ae1kmic (2,m1-1,micro%md1mp(1,i,j),aeromas(1,4))
   CALL ae1kmic (2,m1-1,micro%md2np(1,i,j),aerocon(1,5))
   CALL ae1kmic (2,m1-1,micro%md2mp(1,i,j),aeromas(1,5))
endif
if (isalt > 0) then
   CALL ae1kmic (2,m1-1,micro%salt_film_np(1,i,j),aerocon(1,6))
   CALL ae1kmic (2,m1-1,micro%salt_film_mp(1,i,j),aeromas(1,6))
   CALL ae1kmic (2,m1-1,micro%salt_jet_np(1,i,j) ,aerocon(1,7))
   CALL ae1kmic (2,m1-1,micro%salt_jet_mp(1,i,j) ,aeromas(1,7))
   CALL ae1kmic (2,m1-1,micro%salt_spum_np(1,i,j),aerocon(1,8))
   CALL ae1kmic (2,m1-1,micro%salt_spum_mp(1,i,j),aeromas(1,8))
endif
if (iabcarb > 0) then
   CALL ae1kmic (2,m1-1,micro%abc1np(1,i,j),aerocon(1,9))
   CALL ae1kmic (2,m1-1,micro%abc1mp(1,i,j),aeromas(1,9))
   CALL ae1kmic (2,m1-1,micro%abc2np(1,i,j),aerocon(1,10))
   CALL ae1kmic (2,m1-1,micro%abc2mp(1,i,j),aeromas(1,10))
endif

!Copyback AEROSOL TRACKING VARIABLES
if (iccnlev>=2) then
   if (jnmb(1) >= 1) then
    CALL ae1kmic (2,k3(1),micro%cnmcp(1,i,j),cnmhx(1,1))
    if(itrkepsilon==1) CALL ae1kmic (2,k3(1),micro%snmcp(1,i,j),snmhx(1,1))
    if(itrkdust==1)    CALL ae1kmic (2,k3(1),micro%dnmcp(1,i,j),dnmhx(1,1))
    if(itrkdustifn==1) CALL ae1kmic (2,k3(1),micro%dincp(1,i,j),dinhx(1,1))
    if(itrkregen==1)   CALL ae1kmic (2,k3(1),micro%rnmcp(1,i,j),rnmhx(1,1))
    if(itrkregen==1)   CALL ae1kmic (2,k3(1),micro%rincp(1,i,j),rinhx(1,1))
   endif
   if (jnmb(2) >= 1) then
    CALL ae1kmic (2,k2(11),micro%cnmrp(1,i,j),cnmhx(1,2))
    if(itrkepsilon==1) CALL ae1kmic (2,k2(11),micro%snmrp(1,i,j),snmhx(1,2))
    if(itrkdust==1)    CALL ae1kmic (2,k2(11),micro%dnmrp(1,i,j),dnmhx(1,2))
    if(itrkdustifn==1) CALL ae1kmic (2,k2(11),micro%dinrp(1,i,j),dinhx(1,2))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rnmrp(1,i,j),rnmhx(1,2))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rinrp(1,i,j),rinhx(1,2))
   endif
   if (jnmb(3) >= 1) then
    CALL ae1kmic (2,k3(3),micro%cnmpp(1,i,j),cnmhx(1,3))
    if(itrkepsilon==1) CALL ae1kmic (2,k3(3),micro%snmpp(1,i,j),snmhx(1,3))
    if(itrkdust==1)    CALL ae1kmic (2,k3(3),micro%dnmpp(1,i,j),dnmhx(1,3))
    if(itrkdustifn==1) CALL ae1kmic (2,k3(3),micro%dinpp(1,i,j),dinhx(1,3))
    if(itrkregen==1)   CALL ae1kmic (2,k3(3),micro%rnmpp(1,i,j),rnmhx(1,3))
    if(itrkregen==1)   CALL ae1kmic (2,k3(3),micro%rinpp(1,i,j),rinhx(1,3))
   endif
   if (jnmb(4) >= 1) then
    CALL ae1kmic (2,k2(11),micro%cnmsp(1,i,j),cnmhx(1,4))
    if(itrkepsilon==1) CALL ae1kmic (2,k2(11),micro%snmsp(1,i,j),snmhx(1,4))
    if(itrkdust==1)    CALL ae1kmic (2,k2(11),micro%dnmsp(1,i,j),dnmhx(1,4))
    if(itrkdustifn==1) CALL ae1kmic (2,k2(11),micro%dinsp(1,i,j),dinhx(1,4))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rnmsp(1,i,j),rnmhx(1,4))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rinsp(1,i,j),rinhx(1,4))
   endif
   if (jnmb(5) >= 1) then
    CALL ae1kmic (2,k2(11),micro%cnmap(1,i,j),cnmhx(1,5))
    if(itrkepsilon==1) CALL ae1kmic (2,k2(11),micro%snmap(1,i,j),snmhx(1,5))
    if(itrkdust==1)    CALL ae1kmic (2,k2(11),micro%dnmap(1,i,j),dnmhx(1,5))
    if(itrkdustifn==1) CALL ae1kmic (2,k2(11),micro%dinap(1,i,j),dinhx(1,5))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rnmap(1,i,j),rnmhx(1,5))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rinap(1,i,j),rinhx(1,5))
   endif
   if (jnmb(6) >= 1) then
    CALL ae1kmic (2,k2(11),micro%cnmgp(1,i,j),cnmhx(1,6))
    if(itrkepsilon==1) CALL ae1kmic (2,k2(11),micro%snmgp(1,i,j),snmhx(1,6))
    if(itrkdust==1)    CALL ae1kmic (2,k2(11),micro%dnmgp(1,i,j),dnmhx(1,6))
    if(itrkdustifn==1) CALL ae1kmic (2,k2(11),micro%dingp(1,i,j),dinhx(1,6))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rnmgp(1,i,j),rnmhx(1,6))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%ringp(1,i,j),rinhx(1,6))
   endif
   if (jnmb(7) >= 1) then
    CALL ae1kmic (2,k2(11),micro%cnmhp(1,i,j),cnmhx(1,7))
    if(itrkepsilon==1) CALL ae1kmic (2,k2(11),micro%snmhp(1,i,j),snmhx(1,7))
    if(itrkdust==1)    CALL ae1kmic (2,k2(11),micro%dnmhp(1,i,j),dnmhx(1,7))
    if(itrkdustifn==1) CALL ae1kmic (2,k2(11),micro%dinhp(1,i,j),dinhx(1,7))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rnmhp(1,i,j),rnmhx(1,7))
    if(itrkregen==1)   CALL ae1kmic (2,k2(11),micro%rinhp(1,i,j),rinhx(1,7))
   endif
   if (jnmb(8) >= 1) then
    CALL ae1kmic (2,dtop,micro%cnmdp(1,i,j),cnmhx(1,8))
    if(itrkepsilon==1) CALL ae1kmic (2,dtop,micro%snmdp(1,i,j),snmhx(1,8))
    if(itrkdust==1)    CALL ae1kmic (2,dtop,micro%dnmdp(1,i,j),dnmhx(1,8))
    if(itrkdustifn==1) CALL ae1kmic (2,dtop,micro%dindp(1,i,j),dinhx(1,8))
    if(itrkregen==1)   CALL ae1kmic (2,dtop,micro%rnmdp(1,i,j),rnmhx(1,8))
    if(itrkregen==1)   CALL ae1kmic (2,dtop,micro%rindp(1,i,j),rinhx(1,8))
   endif
   !Regenerated aerosol variables
   CALL ae1kmic (2,m1-1,micro%regen_aero1_np(1,i,j),aerocon(1,aerocat-1))
   CALL ae1kmic (2,m1-1,micro%regen_aero1_mp(1,i,j),aeromas(1,aerocat-1))
   CALL ae1kmic (2,m1-1,micro%regen_aero2_np(1,i,j),aerocon(1,aerocat))
   CALL ae1kmic (2,m1-1,micro%regen_aero2_mp(1,i,j),aeromas(1,aerocat))
   if(itrkepsilon==1) then
    CALL ae1kmic (2,m1-1,micro%resol_aero1_mp(1,i,j),regenmas(1,1))
    CALL ae1kmic (2,m1-1,micro%resol_aero2_mp(1,i,j),regenmas(1,2))
   endif
   !Total aerosol accumulation variables
   micro%pcpraero(i,j) = 0.0
   do lcat=1,ncat
    micro%accpaero(i,j) = micro%accpaero(i,j) + accpaerox(lcat)
    micro%pcpraero(i,j) = micro%pcpraero(i,j) + pcpraerox(lcat)
   enddo
   !Dust accumulation variables
   if(itrkdust==1) then
    micro%pcprdust(i,j) = 0.0
    do lcat=1,ncat
     micro%accpdust(i,j) = micro%accpdust(i,j) + accpdustx(lcat)
     micro%pcprdust(i,j) = micro%pcprdust(i,j) + pcprdustx(lcat)
    enddo
   endif
   if(itrkregen==1) then
    micro%pcprregen(i,j) = 0.0
    do lcat=1,ncat
     micro%accpregen(i,j) = micro%accpregen(i,j) + accpregenx(lcat)
     micro%pcprregen(i,j) = micro%pcprregen(i,j) + pcprregenx(lcat)
    enddo
   endif
endif

!Copyback Immersion freezing nuclei variables
if (iifn==3 .and. iccnlev>=1) then
   if (jnmb(1) >= 5) CALL ae1kmic (2,m1-1,micro%ifnnucp(1,i,j),ifnnucx(1))
   if (jnmb(1) >= 5) CALL ae1kmic (2,k3(1),micro%immercp(1,i,j),immerhx(1,1))
   if (jnmb(2) >= 5) CALL ae1kmic (2,k2(11),micro%immerrp(1,i,j),immerhx(1,2))
   if (jnmb(8) >= 5) CALL ae1kmic (2,dtop,micro%immerdp(1,i,j),immerhx(1,8))
endif

if (jnmb(1) >= 1) then
   CALL ae1kmic (2,k3(1),micro%rcp(1,i,j),rx(1,1))
   if (jnmb(1) >= 5) CALL ae1kmic (2,k3(1),micro%ccp(1,i,j),cx(1,1))
endif

if (jnmb(2) >= 1) then
   CALL ae1kmic (2,k2(11),micro%rrp(1,i,j),rx(1,2))
   CALL ae1kmic (2,k2(11),micro%q2(1,i,j),qx(1,2))
   micro%accpr(i,j) = micro%accpr(i,j) + accpx(2)
   micro%pcprr(i,j) = pcprx(2)
   CALL ae1kmic (2,k2(11),micro%pcpvr(1,i,j),pcpvx(1,2))
   if (jnmb(2) >= 5) CALL ae1kmic (2,k2(11),micro%crp(1,i,j),cx(1,2))
endif

if (jnmb(3) >= 1) then
   CALL ae1kmic (2,k3(3),micro%rpp(1,i,j),rx(1,3))
   micro%accpp(i,j) = micro%accpp(i,j) + accpx(3)
   micro%pcprp(i,j) = pcprx(3)
   CALL ae1kmic (2,k3(3),micro%pcpvp(1,i,j),pcpvx(1,3))
   if (jnmb(3) >= 5) CALL ae1kmic (2,k3(3),micro%cpp(1,i,j),cx(1,3))
endif

if (jnmb(4) >= 1) then
   CALL ae1kmic (2,k2(11),micro%rsp(1,i,j),rx(1,4))
   micro%accps(i,j) = micro%accps(i,j) + accpx(4)
   micro%pcprs(i,j) = pcprx(4)
   CALL ae1kmic (2,k2(11),micro%pcpvs(1,i,j),pcpvx(1,4))
   if (jnmb(4) >= 5) CALL ae1kmic (2,k2(11),micro%csp(1,i,j),cx(1,4))
endif

if (jnmb(5) >= 1) then
   CALL ae1kmic (2,k2(11),micro%rap(1,i,j),rx(1,5))
   micro%accpa(i,j) = micro%accpa(i,j) + accpx(5)
   micro%pcpra(i,j) = pcprx(5)
   CALL ae1kmic (2,k2(11),micro%pcpva(1,i,j),pcpvx(1,5))
   if (jnmb(5) >= 5) CALL ae1kmic (2,k2(11),micro%cap(1,i,j),cx(1,5))
endif

if (jnmb(6) >= 1) then
   CALL ae1kmic (2,k2(11),micro%rgp(1,i,j),rx(1,6))
   CALL ae1kmic (2,k2(11),micro%q6(1,i,j),qx(1,6))
   micro%accpg(i,j) = micro%accpg(i,j) + accpx(6)
   micro%pcprg(i,j) = pcprx(6)
   CALL ae1kmic (2,k2(11),micro%pcpvg(1,i,j),pcpvx(1,6))
   if (jnmb(6) >= 5) CALL ae1kmic (2,k2(11),micro%cgp(1,i,j),cx(1,6))
endif

if (jnmb(7) >= 1) then
   CALL ae1kmic (2,k2(11),micro%rhp(1,i,j),rx(1,7))
   CALL ae1kmic (2,k2(11),micro%q7(1,i,j),qx(1,7))
   micro%accph(i,j) = micro%accph(i,j) + accpx(7)
   micro%pcprh(i,j) = pcprx(7)
   CALL ae1kmic (2,k2(11),micro%pcpvh(1,i,j),pcpvx(1,7))
   if (jnmb(7) >= 5) CALL ae1kmic (2,k2(11),micro%chp(1,i,j),cx(1,7)) 
endif

if (jnmb(8) >= 1) then
   CALL ae1kmic (2,dtop,micro%rdp(1,i,j),rx(1,8))
   micro%accpd(i,j) = micro%accpd(i,j) + accpx(8)
   micro%pcprd(i,j) = pcprx(8)
   CALL ae1kmic (2,dtop,micro%pcpvd(1,i,j),pcpvx(1,8))
   if (jnmb(8) >= 5) CALL ae1kmic (2,dtop,micro%cdp(1,i,j),cx(1,8))  
endif

!Store the microphysics budgets of this column
!Each x<name> holds the amount the process added during this step (see
!range_check). Store it as a rate per second, and add it to the run total
!only when run totals are switched on.
if(imbudget>=1) then
  CALL store_budget_rate (m1,dtlt,xlatheatvap,micro%latheatvapr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xlatheatfrz,micro%latheatfrzr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xnuccldr,micro%nuccldrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xnuccldc,micro%nuccldcr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xnucicer,micro%nucicerr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xnucicec,micro%nucicecr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapliq,micro%vapliqr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapice,micro%vapicer(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapliq,micro%evapliqr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapice,micro%evapicer(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmelt2liqtherm,micro%melt2liqthermr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmelt2raincol,micro%melt2raincolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltvap,micro%meltvapr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltcolmelt,micro%meltcolmeltr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xfreezvap,micro%freezvapr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xfreezcolmelt,micro%freezcolmeltr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xfreezicenuc,micro%freezicenucr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xcld2rain,micro%cld2rainr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xcld2driz,micro%cld2drizr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xdrz2rain,micro%drz2rainr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimecld,micro%rimecldr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimedrz,micro%rimedrzr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimerain,micro%rimerainr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xaggrselfpris,micro%aggrselfprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xaggrselfsnow,micro%aggrselfsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xaggrpspris,micro%aggrpsprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xaggrpssnow,micro%aggrpssnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrainbreakup,micro%rainbreakupr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xcldsiphm,micro%cldsiphmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xdrzsiphm,micro%drzsiphmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrainshed,micro%rainshedr(1,i,j))
  if(imbudgetacc==1) then
    CALL add_to_budget_total (m1,xlatheatvap,micro%acclatheatvap(1,i,j))
    CALL add_to_budget_total (m1,xlatheatfrz,micro%acclatheatfrz(1,i,j))
    CALL add_to_budget_total (m1,xnuccldr,micro%accnuccldr(1,i,j))
    CALL add_to_budget_total (m1,xnuccldc,micro%accnuccldc(1,i,j))
    CALL add_to_budget_total (m1,xnucicer,micro%accnucicer(1,i,j))
    CALL add_to_budget_total (m1,xnucicec,micro%accnucicec(1,i,j))
    CALL add_to_budget_total (m1,xvapliq,micro%accvapliq(1,i,j))
    CALL add_to_budget_total (m1,xvapice,micro%accvapice(1,i,j))
    CALL add_to_budget_total (m1,xevapliq,micro%accevapliq(1,i,j))
    CALL add_to_budget_total (m1,xevapice,micro%accevapice(1,i,j))
    CALL add_to_budget_total (m1,xmelt2liqtherm,micro%accmelt2liqtherm(1,i,j))
    CALL add_to_budget_total (m1,xmelt2raincol,micro%accmelt2raincol(1,i,j))
    CALL add_to_budget_total (m1,xmeltvap,micro%accmeltvap(1,i,j))
    CALL add_to_budget_total (m1,xmeltcolmelt,micro%accmeltcolmelt(1,i,j))
    CALL add_to_budget_total (m1,xfreezvap,micro%accfreezvap(1,i,j))
    CALL add_to_budget_total (m1,xfreezcolmelt,micro%accfreezcolmelt(1,i,j))
    CALL add_to_budget_total (m1,xfreezicenuc,micro%accfreezicenuc(1,i,j))
    CALL add_to_budget_total (m1,xcld2rain,micro%acccld2rain(1,i,j))
    CALL add_to_budget_total (m1,xcld2driz,micro%acccld2driz(1,i,j))
    CALL add_to_budget_total (m1,xdrz2rain,micro%accdrz2rain(1,i,j))
    CALL add_to_budget_total (m1,xrimecld,micro%accrimecld(1,i,j))
    CALL add_to_budget_total (m1,xrimedrz,micro%accrimedrz(1,i,j))
    CALL add_to_budget_total (m1,xrimerain,micro%accrimerain(1,i,j))
    CALL add_to_budget_total (m1,xaggrselfpris,micro%accaggrselfpris(1,i,j))
    CALL add_to_budget_total (m1,xaggrselfsnow,micro%accaggrselfsnow(1,i,j))
    CALL add_to_budget_total (m1,xaggrpspris,micro%accaggrpspris(1,i,j))
    CALL add_to_budget_total (m1,xaggrpssnow,micro%accaggrpssnow(1,i,j))
    CALL add_to_budget_total (m1,xrainbreakup,micro%accrainbreakup(1,i,j))
    CALL add_to_budget_total (m1,xcldsiphm,micro%acccldsiphm(1,i,j))
    CALL add_to_budget_total (m1,xdrzsiphm,micro%accdrzsiphm(1,i,j))
    CALL add_to_budget_total (m1,xrainshed,micro%accrainshed(1,i,j))
  endif
endif
! Aerosol regenerated by evaporation, from vapflux(). This ADDS to
! regen_aero*_nr/_mr rather than storing them, because adj1() writes the same
! arrays for the aerosol it restores from categories driven below rxmin. Both
! sources together make up the regeneration source. regen_budget_step_finish()
! divides the step's total by dtlt at the end of the step.
if(imbudget>=1 .and. iccnlev>=2) then
  CALL add_to_regen_budget (m1,xregenaero1n,micro%regen_aero1_nr(1,i,j))
  CALL add_to_regen_budget (m1,xregenaero1m,micro%regen_aero1_mr(1,i,j))
  CALL add_to_regen_budget (m1,xregenaero2n,micro%regen_aero2_nr(1,i,j))
  CALL add_to_regen_budget (m1,xregenaero2m,micro%regen_aero2_mr(1,i,j))
endif
if(imbudget>=2) then
  CALL store_budget_rate (m1,dtlt,xinuchomr,micro%inuchomrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinuccontr,micro%inuccontrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinucifnr,micro%inucifnrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinuchazr,micro%inuchazrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinuchomc,micro%inuchomcr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinuccontc,micro%inuccontcr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinucifnc,micro%inucifncr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xinuchazc,micro%inuchazcr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapcld,micro%vapcldr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvaprain,micro%vaprainr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvappris,micro%vapprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapsnow,micro%vapsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapaggr,micro%vapaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapgrau,micro%vapgraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvaphail,micro%vaphailr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xvapdriz,micro%vapdrizr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapcld,micro%evapcldr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevaprain,micro%evaprainr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevappris,micro%evapprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapsnow,micro%evapsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapaggr,micro%evapaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapgrau,micro%evapgraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevaphail,micro%evaphailr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xevapdriz,micro%evapdrizr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltpristhm,micro%meltpristhmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltsnowthm,micro%meltsnowthmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltaggrthm,micro%meltaggrthmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltgrauthm,micro%meltgrauthmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmelthailthm,micro%melthailthmr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltpriscol,micro%meltpriscolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltsnowcol,micro%meltsnowcolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltaggrcol,micro%meltaggrcolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmeltgraucol,micro%meltgraucolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xmelthailcol,micro%melthailcolr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimecldsnow,micro%rimecldsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimecldaggr,micro%rimecldaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimecldgrau,micro%rimecldgraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimecldhail,micro%rimecldhailr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimedrzsnow,micro%rimedrzsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimedrzaggr,micro%rimedrzaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimedrzgrau,micro%rimedrzgraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimedrzhail,micro%rimedrzhailr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimerainpris,micro%rimerainprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimerainsnow,micro%rimerainsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimerainaggr,micro%rimerainaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimeraingrau,micro%rimeraingraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xrimerainhail,micro%rimerainhailr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xsipnum,micro%sipnumr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xsipmass,micro%sipmassr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewn,micro%hnewnr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewnpris,micro%hnewnprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewnsnow,micro%hnewnsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewnaggr,micro%hnewnaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewngrau,micro%hnewngraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewnrime,micro%hnewnrimer(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewmpris,micro%hnewmprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewmsnow,micro%hnewmsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewmaggr,micro%hnewmaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewmgrau,micro%hnewmgraur(1,i,j))
  CALL store_budget_rate (m1,dtlt,xhnewmrime,micro%hnewmrimer(1,i,j))
  CALL store_budget_rate (m1,dtlt,xpsxferm,micro%psxfermr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xpsxfernpris,micro%psxfernprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xpsxfernsnow,micro%psxfernsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewn,micro%gnewnr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewnpris,micro%gnewnprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewnsnow,micro%gnewnsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewnaggr,micro%gnewnaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewnrime,micro%gnewnrimer(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewmpris,micro%gnewmprisr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewmsnow,micro%gnewmsnowr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewmaggr,micro%gnewmaggrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xgnewmrime,micro%gnewmrimer(1,i,j))
  if(imbudgetacc==1) then
    CALL add_to_budget_total (m1,xinuchomr,micro%accinuchomr(1,i,j))
    CALL add_to_budget_total (m1,xinuccontr,micro%accinuccontr(1,i,j))
    CALL add_to_budget_total (m1,xinucifnr,micro%accinucifnr(1,i,j))
    CALL add_to_budget_total (m1,xinuchazr,micro%accinuchazr(1,i,j))
    CALL add_to_budget_total (m1,xinuchomc,micro%accinuchomc(1,i,j))
    CALL add_to_budget_total (m1,xinuccontc,micro%accinuccontc(1,i,j))
    CALL add_to_budget_total (m1,xinucifnc,micro%accinucifnc(1,i,j))
    CALL add_to_budget_total (m1,xinuchazc,micro%accinuchazc(1,i,j))
    CALL add_to_budget_total (m1,xvapcld,micro%accvapcld(1,i,j))
    CALL add_to_budget_total (m1,xvaprain,micro%accvaprain(1,i,j))
    CALL add_to_budget_total (m1,xvappris,micro%accvappris(1,i,j))
    CALL add_to_budget_total (m1,xvapsnow,micro%accvapsnow(1,i,j))
    CALL add_to_budget_total (m1,xvapaggr,micro%accvapaggr(1,i,j))
    CALL add_to_budget_total (m1,xvapgrau,micro%accvapgrau(1,i,j))
    CALL add_to_budget_total (m1,xvaphail,micro%accvaphail(1,i,j))
    CALL add_to_budget_total (m1,xvapdriz,micro%accvapdriz(1,i,j))
    CALL add_to_budget_total (m1,xevapcld,micro%accevapcld(1,i,j))
    CALL add_to_budget_total (m1,xevaprain,micro%accevaprain(1,i,j))
    CALL add_to_budget_total (m1,xevappris,micro%accevappris(1,i,j))
    CALL add_to_budget_total (m1,xevapsnow,micro%accevapsnow(1,i,j))
    CALL add_to_budget_total (m1,xevapaggr,micro%accevapaggr(1,i,j))
    CALL add_to_budget_total (m1,xevapgrau,micro%accevapgrau(1,i,j))
    CALL add_to_budget_total (m1,xevaphail,micro%accevaphail(1,i,j))
    CALL add_to_budget_total (m1,xevapdriz,micro%accevapdriz(1,i,j))
    CALL add_to_budget_total (m1,xmeltpristhm,micro%accmeltpristhm(1,i,j))
    CALL add_to_budget_total (m1,xmeltsnowthm,micro%accmeltsnowthm(1,i,j))
    CALL add_to_budget_total (m1,xmeltaggrthm,micro%accmeltaggrthm(1,i,j))
    CALL add_to_budget_total (m1,xmeltgrauthm,micro%accmeltgrauthm(1,i,j))
    CALL add_to_budget_total (m1,xmelthailthm,micro%accmelthailthm(1,i,j))
    CALL add_to_budget_total (m1,xmeltpriscol,micro%accmeltpriscol(1,i,j))
    CALL add_to_budget_total (m1,xmeltsnowcol,micro%accmeltsnowcol(1,i,j))
    CALL add_to_budget_total (m1,xmeltaggrcol,micro%accmeltaggrcol(1,i,j))
    CALL add_to_budget_total (m1,xmeltgraucol,micro%accmeltgraucol(1,i,j))
    CALL add_to_budget_total (m1,xmelthailcol,micro%accmelthailcol(1,i,j))
    CALL add_to_budget_total (m1,xrimecldsnow,micro%accrimecldsnow(1,i,j))
    CALL add_to_budget_total (m1,xrimecldaggr,micro%accrimecldaggr(1,i,j))
    CALL add_to_budget_total (m1,xrimecldgrau,micro%accrimecldgrau(1,i,j))
    CALL add_to_budget_total (m1,xrimecldhail,micro%accrimecldhail(1,i,j))
    CALL add_to_budget_total (m1,xrimedrzsnow,micro%accrimedrzsnow(1,i,j))
    CALL add_to_budget_total (m1,xrimedrzaggr,micro%accrimedrzaggr(1,i,j))
    CALL add_to_budget_total (m1,xrimedrzgrau,micro%accrimedrzgrau(1,i,j))
    CALL add_to_budget_total (m1,xrimedrzhail,micro%accrimedrzhail(1,i,j))
    CALL add_to_budget_total (m1,xrimerainpris,micro%accrimerainpris(1,i,j))
    CALL add_to_budget_total (m1,xrimerainsnow,micro%accrimerainsnow(1,i,j))
    CALL add_to_budget_total (m1,xrimerainaggr,micro%accrimerainaggr(1,i,j))
    CALL add_to_budget_total (m1,xrimeraingrau,micro%accrimeraingrau(1,i,j))
    CALL add_to_budget_total (m1,xrimerainhail,micro%accrimerainhail(1,i,j))
    CALL add_to_budget_total (m1,xsipnum,micro%accsipnum(1,i,j))
    CALL add_to_budget_total (m1,xsipmass,micro%accsipmass(1,i,j))
    CALL add_to_budget_total (m1,xhnewn,micro%acchnewn(1,i,j))
    CALL add_to_budget_total (m1,xhnewnpris,micro%acchnewnpris(1,i,j))
    CALL add_to_budget_total (m1,xhnewnsnow,micro%acchnewnsnow(1,i,j))
    CALL add_to_budget_total (m1,xhnewnaggr,micro%acchnewnaggr(1,i,j))
    CALL add_to_budget_total (m1,xhnewngrau,micro%acchnewngrau(1,i,j))
    CALL add_to_budget_total (m1,xhnewnrime,micro%acchnewnrime(1,i,j))
    CALL add_to_budget_total (m1,xhnewmpris,micro%acchnewmpris(1,i,j))
    CALL add_to_budget_total (m1,xhnewmsnow,micro%acchnewmsnow(1,i,j))
    CALL add_to_budget_total (m1,xhnewmaggr,micro%acchnewmaggr(1,i,j))
    CALL add_to_budget_total (m1,xhnewmgrau,micro%acchnewmgrau(1,i,j))
    CALL add_to_budget_total (m1,xhnewmrime,micro%acchnewmrime(1,i,j))
    CALL add_to_budget_total (m1,xpsxferm,micro%accpsxferm(1,i,j))
    CALL add_to_budget_total (m1,xpsxfernpris,micro%accpsxfernpris(1,i,j))
    CALL add_to_budget_total (m1,xpsxfernsnow,micro%accpsxfernsnow(1,i,j))
    CALL add_to_budget_total (m1,xgnewn,micro%accgnewn(1,i,j))
    CALL add_to_budget_total (m1,xgnewnpris,micro%accgnewnpris(1,i,j))
    CALL add_to_budget_total (m1,xgnewnsnow,micro%accgnewnsnow(1,i,j))
    CALL add_to_budget_total (m1,xgnewnaggr,micro%accgnewnaggr(1,i,j))
    CALL add_to_budget_total (m1,xgnewnrime,micro%accgnewnrime(1,i,j))
    CALL add_to_budget_total (m1,xgnewmpris,micro%accgnewmpris(1,i,j))
    CALL add_to_budget_total (m1,xgnewmsnow,micro%accgnewmsnow(1,i,j))
    CALL add_to_budget_total (m1,xgnewmaggr,micro%accgnewmaggr(1,i,j))
    CALL add_to_budget_total (m1,xgnewmrime,micro%accgnewmrime(1,i,j))
  endif
endif
if(imbudget==3 .and. idust>=1) then
  CALL store_budget_rate (m1,dtlt,xdust1cldr,micro%dust1cldrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xdust2cldr,micro%dust2cldrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xdust1drzr,micro%dust1drzrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xdust2drzr,micro%dust2drzrr(1,i,j))
  if(imbudgetacc==1) then
    CALL add_to_budget_total (m1,xdust1cldr,micro%accdust1cldr(1,i,j))
    CALL add_to_budget_total (m1,xdust2cldr,micro%accdust2cldr(1,i,j))
    CALL add_to_budget_total (m1,xdust1drzr,micro%accdust1drzr(1,i,j))
    CALL add_to_budget_total (m1,xdust2drzr,micro%accdust2drzr(1,i,j))
  endif
endif
if(imbudget==3 .and. iccnlev>=2) then
  CALL store_budget_rate (m1,dtlt,xregen1cldr,micro%regen1cldrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xregen2cldr,micro%regen2cldrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xregen1drzr,micro%regen1drzrr(1,i,j))
  CALL store_budget_rate (m1,dtlt,xregen2drzr,micro%regen2drzrr(1,i,j))
  if(imbudgetacc==1) then
    CALL add_to_budget_total (m1,xregen1cldr,micro%accregen1cldr(1,i,j))
    CALL add_to_budget_total (m1,xregen2cldr,micro%accregen2cldr(1,i,j))
    CALL add_to_budget_total (m1,xregen1drzr,micro%accregen1drzr(1,i,j))
    CALL add_to_budget_total (m1,xregen2drzr,micro%accregen2drzr(1,i,j))
  endif
endif

return
END SUBROUTINE copyback

!##############################################################################
Subroutine store_budget_rate (m1,dtlt,step_amount,budget_rate)

! Store one column of a microphysics budget process as an instantaneous rate.
!
! step_amount is the per-column work vector x<name>. range_check() zeroes it
! at the start of every model step and the microphysics adds each process
! increment to it, so it holds the amount added during this single step.
! Dividing by the step length dtlt gives the rate per second over the step,
! which is the "instantaneous" rate written to the output.
!
! Level 1 lies below the ground surface. It takes the value of level 2, the
! first level above ground, as the hydrometeor fields do.

implicit none

integer :: m1,k
real :: dtlt
real, dimension(m1) :: step_amount,budget_rate

! Convert this step's amount into a rate per second
do k = 1,m1
   budget_rate(k) = step_amount(k) / dtlt
enddo

! Copy the first level above ground into the below-ground level
budget_rate(1) = budget_rate(2)

return
END SUBROUTINE store_budget_rate

!##############################################################################
Subroutine add_to_regen_budget (m1,step_amount,budget)

! Add one column of evaporation-regenerated aerosol to the regeneration budget.
!
! This differs from store_budget_rate and add_to_budget_total in two ways.
!
! First it adds rather than stores, because the regeneration budget has two
! producers within one model step: adj1() (mic_adj.f90), which restores the
! aerosol left in a hydrometeor category driven below rxmin, and vapflux()
! (mic_vap.f90), which returns aerosol as hydrometeors evaporate. Storing
! would throw away whichever ran first.
!
! Second it leaves level 1 alone. The below-ground level is set from level 2
! once per step, in regen_budget_step_finish(), after both producers have run
! and the total has been turned into a rate.

implicit none

integer :: m1,k
real, dimension(m1) :: step_amount,budget

do k = 1,m1
   budget(k) = budget(k) + step_amount(k)
enddo

return
END SUBROUTINE add_to_regen_budget

!##############################################################################
Subroutine add_to_budget_total (m1,step_amount,budget_total)

! Add one column of a microphysics budget process to its run total.
!
! The run total (acc<name>, allocated only when IMBUDGETACC=1) starts at zero
! and is never reset, in the same way ACCPR accumulates precipitation. Its
! value therefore does not depend on how often output files are written.
!
! Level 1 lies below the ground surface. It takes the value of level 2, the
! first level above ground, as the hydrometeor fields do.

implicit none

integer :: m1,k
real, dimension(m1) :: step_amount,budget_total

! Add this step's amount to the run total
do k = 1,m1
   budget_total(k) = budget_total(k) + step_amount(k)
enddo

! Copy the first level above ground into the below-ground level
budget_total(1) = budget_total(2)

return
END SUBROUTINE add_to_budget_total

!##############################################################################
Subroutine calc_lhr_vap (k1,k2)

! This routine computes the change to potential temperature associated
! with all of the RAMS microphysics vapor diffusion processes. It assumes
! that the heat storage and mixing ratios were stored before calls to vapor
! diffusion and accounts for fractional liquid/ice on hail and graupel. It uses
! the "jnmb" vector to determine whether changes to a given species are
! predicted. At this time, it does not differentiate between liquid and
! ice diffusion, nor does it keep track of condensation vs. evaporation.

use rconstants
use micphys

implicit none

integer :: lcat,k
integer, dimension(11) :: k1,k2
real :: temp,fracliq1,fracliq2,latheat,rxchange

if(imbudget>=1)then

 ! For each category, compute the change due to vapor transfer and apply to theta
 do lcat=1,ncat
  if (jnmb(lcat) .ge. 1) then
    do k=k1(lcat),k2(lcat)

      ! Vapor to liquid
      if (lcat .eq. 1 .or. lcat .eq. 2 .or. lcat .eq. 8) then
        if (lhrtheta) then
            latheat =(alvl/pitot(k))*(rx(k,lcat)-rx_lhr(k,lcat)) 
          else
            latheat = alvl * cpi * (rx(k,lcat)-rx_lhr(k,lcat))
        endif
        xlatheatvap(k) = xlatheatvap(k) + latheat
      endif

      ! Vapor to ice
      if (lcat .eq. 3 .or. lcat .eq. 4 .or. lcat .eq. 5) then
        if (lhrtheta) then
            latheat =(alvi/pitot(k))*(rx(k,lcat)-rx_lhr(k,lcat)) 
          else
            latheat = alvi * cpi *(rx(k,lcat)-rx_lhr(k,lcat)) 
        endif
        xlatheatvap(k) = xlatheatvap(k) + latheat
      endif

      ! Account for fractional liquid in graupel and hail categories
      if (lcat .eq. 6 .or. lcat .eq. 7) then
        ! Get fraction of liquid from old values
        CALL qtc (qx_lhr(k,lcat),temp,fracliq1)
        ! Get fraction of liquid from new values
        CALL qtc (qx(k,lcat),    temp,fracliq2)

        ! First calculate vapor depsition 
        if (lhrtheta) then
            latheat = (alvi/pitot(k)) * &
              (rx(k,lcat)*(1.-fracliq1)-rx_lhr(k,lcat)*(1.-fracliq1))
        else
            latheat = alvi * cpi * &
              (rx(k,lcat)*(1.-fracliq1)-rx_lhr(k,lcat)*(1.-fracliq1))
        endif
        xlatheatvap(k) = xlatheatvap(k) + latheat

        ! Vapor exchange with the liquid fraction releases the vaporization heat
        if (lhrtheta) then
            latheat = (alvl/pitot(k)) * (rx(k,lcat)-rx_lhr(k,lcat)) * fracliq1
        else
            latheat = alvl * cpi * (rx(k,lcat)-rx_lhr(k,lcat)) * fracliq1
        endif
        xlatheatvap(k) = xlatheatvap(k) + latheat

        ! Now calculate melting
        if (lhrtheta) then
            latheat = (alli/pitot(k)) * &
              (rx(k,lcat)*(1.-fracliq2)-rx(k,lcat)*(1.-fracliq1))
        else
            latheat = alli * cpi * &
              (rx(k,lcat)*(1.-fracliq2)-rx(k,lcat)*(1.-fracliq1))
        endif
        xlatheatfrz(k) = xlatheatfrz(k) + latheat

        ! Compute total freezing or melting and enter as positive values 
        rxchange = (rx(k,lcat)*(1.-fracliq2)-rx(k,lcat)*(1.-fracliq1))
        if (rxchange >= 0.0) then
          xfreezvap(k) = xfreezvap(k) + rxchange*budget_scalet
        else
          xmeltvap(k)  = xmeltvap(k)  - rxchange*budget_scalet
        endif
      endif

    enddo
  endif
 enddo

endif

return
END SUBROUTINE calc_lhr_vap

!##############################################################################
Subroutine calc_lhr_collmelt (m1)

! This routine computes the change to potential temperature associated
! with all of the RAMS microphysics collision freezing/melting processes. It 
! assumes that the heat storage and mixing ratios were stored before calls to 
! colxfers and accounts for fractional liquid/ice on hail and graupel. It uses
! the "jnmb" vector to determine whether changes to a given species are
! predicted. At this time, it does not differentiate between freezing and
! melting--it only computes the net effect of all freezing/melting processes
! on the potential temperature.

use rconstants
use micphys

implicit none

integer :: m1,lcat,k
real :: fracliq1, fracliq2, temp
real, dimension(m1) :: rliq1,rice1,rliq2,rice2

if(imbudget>=1)then

 ! Compute total liquid and ice amounts before and after collisions/melting
 rliq1 = 0.
 rice1 = 0.
 rliq2 = 0.
 rice2 = 0.
 do lcat=1,ncat
  if (jnmb(lcat) .ge. 1) then
    do k=2,m1
      if (lcat.eq.1 .or. lcat.eq.2 .or. lcat.eq.8) then ! liquid only
        rliq1(k) = rliq1(k) + rx_lhr(k,lcat)
        rliq2(k) = rliq2(k) + rx(k,lcat)
      elseif (lcat.eq.3 .or. lcat.eq.4 .or. lcat.eq.5) then ! ice only
        rice1(k) = rice1(k) + rx_lhr(k,lcat)
        rice2(k) = rice2(k) + rx(k,lcat)
      elseif (lcat.eq.6 .or. lcat.eq.7) then !mixed phase
        !Get liquid fractions
        CALL qtc (qx_lhr(k,lcat),temp,fracliq1)
        CALL qtc (qx(k,lcat),    temp,fracliq2)
        !Accumulate liquid and ice
        rliq1(k) = rliq1(k) + rx_lhr(k,lcat) * fracliq1
        rliq2(k) = rliq2(k) + rx(k,lcat)     * fracliq2
        rice1(k) = rice1(k) + rx_lhr(k,lcat) * (1.-fracliq1)
        rice2(k) = rice2(k) + rx(k,lcat)     * (1.-fracliq2)      
      endif
    enddo
  endif
 enddo

 ! Heating/cooling is due to change in net liquid vs. ice mass only
 do k=2,m1
   if (lhrtheta) then
    xlatheatfrz(k) = xlatheatfrz(k) + (alli/pitot(k))*(rice2(k)-rice1(k))
   else
    xlatheatfrz(k) = xlatheatfrz(k) +  alli * cpi * (rice2(k)-rice1(k))
   endif
   ! Compute total freezing or melting and enter as positive values
   if (rice2(k)-rice1(k) >= 0.0) then
     xfreezcolmelt(k) = xfreezcolmelt(k) + (rice2(k)-rice1(k))*budget_scalet
   else
     xmeltcolmelt(k)  = xmeltcolmelt(k)  - (rice2(k)-rice1(k))*budget_scalet
   endif
 enddo

endif

return
END SUBROUTINE calc_lhr_collmelt

!##############################################################################
Subroutine calc_lhr_cldnuc (k1,k2)

! This routine computes the change to potential temperature associated
! with cloud nucleation in RAMS microphysics. It assumes that the mass mixing
! ratios were stored before calls to cldnuc (hail/graupel are not considered
! here, and so there is no need to store the heat storage vectors). It uses
! the "jnmb" vector to determine whether changes to a given species are
! predicted. At this time, it does not differentiate between nucleation and
! evaporation--it only computes the net effect of the nucleation processes
! on the potential temperature.

use rconstants
use micphys

implicit none

integer :: k
integer, dimension(11) :: k1,k2

if(imbudget>=1)then

 ! Cloud nucleation only changes the mixing ratio 
 ! (and number concentration) of cloud1 and cloud2
 if (jnmb(1) .ge. 1) then
  do k=k1(1),k2(1)
    if (lhrtheta) then
      xlatheatvap(k) = xlatheatvap(k) + (alvl/pitot(k))*(rx(k,1)-rx_lhr(k,1))
    else
      xlatheatvap(k) = xlatheatvap(k) +  alvl * cpi * (rx(k,1)-rx_lhr(k,1))
    endif
  enddo
 endif
 if (jnmb(8) .ge. 1) then
  do k=k1(8),k2(8)
    if (lhrtheta) then
      xlatheatvap(k) = xlatheatvap(k) + (alvl/pitot(k))*(rx(k,8)-rx_lhr(k,8))
    else
      xlatheatvap(k) = xlatheatvap(k) +  alvl * cpi * (rx(k,8)-rx_lhr(k,8))
    endif
  enddo
 endif

endif

return
END SUBROUTINE calc_lhr_cldnuc

!##############################################################################
Subroutine calc_lhr_icenuc (k1,k2)

! This routine computes the change to potential temperature associated
! with ice nucleation in RAMS microphysics. It assumes that the mass mixing
! ratios were stored before calls to icenuc (hail/graupel are not considered
! here, and so there is no need to store the heat storage vectors). It uses
! the "jnmb" vector to determine whether changes to a given species are
! predicted. At this time, it does not differentiate between nucleation and
! sublimation--it only computes the net effect of the nucleation processes
! on the potential temperature.

use rconstants
use micphys

implicit none

integer :: k
integer, dimension(11) :: k1,k2
real, dimension(nzpmax) :: vapdep

if(imbudget>=1)then

 ! Ice nucleation only changes the mixing ratio 
 ! (and number concentration) of pristine ice
 if (jnmb(3) .ge. 1) then
  ! Some comes from contact nucleation and homogeneous freezing of cloud1 and cloud2,
  ! and some from vapor deposition...
  ! These need to be treated seperately due to different latent heats...
  
  ! First, changes in cloud1 and cloud2 from
  ! (contact nucleation + immersion freezing nucleation + homogeneous freezing nucleation)
  if (jnmb(1) .ge. 1) then
    do k=k1(1),k2(1) ! Loss of cloud1
      if (lhrtheta) then
        xlatheatfrz(k) = xlatheatfrz(k) - (alli/pitot(k))*(rx(k,1)-rx_lhr(k,1))
      else
        xlatheatfrz(k) = xlatheatfrz(k) - alli * cpi * (rx(k,1)-rx_lhr(k,1))
      endif
      ! Compute freezing from (contact nucleation + immersion freezing nucleation +
      ! homogeneous freezing nucleation)
      xfreezicenuc(k) = xfreezicenuc(k) - (rx(k,1)-rx_lhr(k,1))*budget_scalet
    enddo
  endif
  if (jnmb(8) .ge. 1) then
    do k=k1(8),k2(8) ! Loss of cloud2
      if (lhrtheta) then
        xlatheatfrz(k) = xlatheatfrz(k) - (alli/pitot(k))*(rx(k,8)-rx_lhr(k,8))
      else
        xlatheatfrz(k) = xlatheatfrz(k) - alli * cpi * (rx(k,8)-rx_lhr(k,8))
      endif
      ! Compute freezing from (contact nucleation + immersion freezing nucleation +
      ! homogeneous freezing nucleation)
      xfreezicenuc(k) = xfreezicenuc(k) - (rx(k,8)-rx_lhr(k,8))*budget_scalet
    enddo
  endif

  ! Then, changes in pristine ice minus changes in 
  ! cloud1 and cloud2 (vapor deposition + haze nucleation)
  do k=k1(3),k2(3)
    ! First, compute total change in pristine ice (should be positive)
    vapdep(k) = (rx(k,3)-rx_lhr(k,3))
    ! Then, subtract off contributions from cloud1 and cloud2
    if (jnmb(1) .ge. 1) vapdep(k) = vapdep(k) - (rx_lhr(k,1)-rx(k,1))
    if (jnmb(8) .ge. 1) vapdep(k) = vapdep(k) - (rx_lhr(k,8)-rx(k,8))
    ! Finally, compute change to theta due to vapor deposition...
    if (lhrtheta) then
      xlatheatvap(k) = xlatheatvap(k) + (alvi/pitot(k)) * vapdep(k)
    else
      xlatheatvap(k) = xlatheatvap(k) +  alvi * cpi * vapdep(k)
    endif
  enddo

 endif ! End test for whether pristine ice is predicted

 ! Immersion freezing of rain: the lost rain froze into graupel or hail
 if (jnmb(2) .ge. 1) then
  do k=k1(2),k2(2)
    if (lhrtheta) then
      xlatheatfrz(k) = xlatheatfrz(k) - (alli/pitot(k))*(rx(k,2)-rx_lhr(k,2))
    else
      xlatheatfrz(k) = xlatheatfrz(k) - alli * cpi * (rx(k,2)-rx_lhr(k,2))
    endif
    xfreezicenuc(k) = xfreezicenuc(k) - (rx(k,2)-rx_lhr(k,2))*budget_scalet
  enddo
 endif

endif

return
END SUBROUTINE calc_lhr_icenuc
