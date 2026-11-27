!##############################################################################
Module micphys

use grid_dims

implicit none

!--------------------------------------------------------------------------
!     The product [(nthz-1)  * dthz ] must equal 25.0.
!     The product [(nrhhz-1) * drhhz] must equal 0.18.
!     The product [(ntc-1)   * dtc  ] must equal 20.0.
!     The product [(ndnc-1)  * ddnc ] must equal 20.e-6.

integer, parameter :: nthz=26,nrhhz=10,ngam=5000,ninc=201   &
                     ,ndns=15,ntc=21,ndnc=11                &
                     ,ndcc=60,ndcd=20,ndccr=15,nrrcr=30     &
                     ,ndrcr=30                              &
                     ,ncat=8,nhcat=16,npairc=101,npairr=147 &
                     ,nembc=20
real, parameter    :: dtc=1.,ddnc=2.e-6 ,dthz=1.,drhhz=.02
real, parameter    :: budget_scalet=1.,budget_scalent=1.e-3
real, parameter    :: rxmin=1.e-16,cxmin=1.e-5

!IDIFFPERTS
!0=normal scalar diffusion
!1=diffuse perturbations THP,RTP from 3D base state
!2=diffuse perturbations THP,RTP from 3D current domain-mean state
!3=diffuse perturbations THP,RTP from 3D varfile state
integer :: idiffperts

!--------------------------------------------------------------------------
integer :: level,icloud,idriz,irain,ipris,isnow,iaggr,igraup,ihail      &
  ,irime,iplaws,iaerosol,idust,idustloft,iabcarb,isalt,iaerorad,iifn    &
  ,imbudget,imbudgetacc,isedim,itrkepsilon,itrkdust,itrkdustifn,iaerodep,icheckmic  &
  ,iaeroprnt,iaerohist,iifn_formula,iscm,iscmx,iscmy,ikernela,itrkregen,iaeroregen &
  ,isip

integer, dimension(maxgrds) :: iaerolbc,ico2lbc
real, dimension(maxgrds) :: bctau

integer, dimension(ncat)        :: jnmb
integer, dimension(nhcat,nhcat) :: ipairc,ipairr
integer, dimension(31,100,2)    :: jhabtab
integer, dimension(nzpmax,ncat) :: jhcat,ict1,ict2

logical, parameter :: lhrtheta = .true.

real :: cparm,dparm,rparm,pparm,sparm,aparm,gparm,hparm         &
       ,rictmin,rictmax,dps,dps2                                &
       ,d1min,d1max,d2min,d2max,d3min,d3minx,d3max,r3min,r3max  &
       ,d1ecr,d2ecr,d3ecr,r3ecr                                 &
       ,colf,pi4dt,sedtime0,sedtime1                            &
       ,dimin,diminx,dimax,rimin,rimax,dieci,rieci,scmtime

real, dimension(ncat)  :: emb0,emb1,gnu,parm,emb0log,emb1log,dict
real, dimension(nhcat) :: shape,cfmas,pwmas,cfvt,pwvt,dpsmi,cfden,pwden  &
                         ,cfemb0,cfen0,pwemb0,pwen0,frefac1,frefac2  &
                         ,dnfac,sipfac,pwmasi,ch1,ch3,cdp1,pwvtmasi
real, dimension(nzpmax) :: tair,tairc,tairstrc,til,rvstr,press,pitot  &
                          ,rliq,rice,qhydm,rvlsair,rvisair,rvs0,thrmcon  &
                          ,vapdif,dynvisc,rdynvsci,denfac,dn0i,colfacr  &
                          ,colfacr2,colfacc,colfacc2,sumuy,sumuz,sumvr  &
                          ,scrmic1,scrmic2,scrmic3
real, dimension(nzpmax,ncat) :: rx,cx,qr,qx,tx,pcpvx,emb,vap,ttest,wct1  &
                               ,wct2,sb,sd,se,sf,sg,sh,sm,ss,su,sw,sy,sz &
                               ,rx_lhr,qx_lhr
real, dimension(nzpmax,2)  :: tref,rvsref,rvsrefp
real, dimension(nzpmax,9)  :: sa
real, dimension(nzpmax,12) :: eff

!Arrays for pristine ice - rain collisions
real,dimension(95) :: rdbF94
real,dimension(94) :: radF94,ramF94,avtF94

real, dimension(nzpmax,ncat,ncat) :: rxfer,qrxfer,enxfer
real, dimension(nhcat,maxgrds)    :: dispemb0,dispemb1,ch2

real, dimension(nembc,nembc,npairc) :: coltabc
real, dimension(nembc,nembc,npairr) :: coltabr

real, dimension(nrhhz,nthz)       :: frachz
real, dimension(ndnc,ntc,maxgrds) :: fracc
real, dimension(4)                :: gamm,gamn1
real, dimension(ngam,3)           :: gam
real, dimension(ngam,2)           :: gaminc
real, dimension(2,ngam)           :: gamsip13,gamsip24
real, dimension(ninc,nhcat)       :: rmlttab
real, dimension(ninc,nhcat)       :: enmlttab
real, dimension(ninc,ndns)        :: shedtab
real, dimension(2)                :: sc,sk,sl
real, dimension(8)                :: sj,pcprx,accpx

!Lookup tables for droplet autoconversion and liquid collection
real, dimension(ndcc)        :: r1tabcc,c1tabcc,c2tabcc
real, dimension(ndcc)        :: r2tabdd,c2tabdd,c3tabdd
real, dimension(ndcd,ndcd)   :: r1tabcd,c1tabcd,r2tabcd,c2tabcd
real, dimension(ndccr,nrrcr,ndrcr)  :: r1tabcr,c1tabcr,r2tabcr,c2tabcr

character(len=strl1) :: dustfile

!Lookup table arrays for Binned Riming Scheme
real, dimension(ndccr,nrrcr,ndrcr,4) :: r1tabci,c1tabci,r2tabci,c2tabci &
                                       ,r1rimer,r2rimer

!******Variables Needed for COMPUTING BUDGETS ******************************
!For imbudget>=1
real, dimension(nzpmax) :: xlatheatvap,xlatheatfrz &
,xnuccldr,xnuccldc,xnucicer,xnucicec                                  &
,xvapliq,xvapice,xevapliq,xevapice                                    &
,xmelt2liqtherm,xmelt2raincol,xmeltvap,xmeltcolmelt                   &
,xfreezvap,xfreezcolmelt,xfreezicenuc                                  &
,xcld2rain,xcld2driz,xdrz2rain                                         &
,xrimecld,xrimedrz,xrimerain                                           &
,xaggrselfpris,xaggrselfsnow,xaggrpspris,xaggrpssnow                  &
,xrainbreakup,xcldsiphm,xdrzsiphm,xrainshed                           &
,xcld2rain_tmp,xcld2driz_tmp,xdrz2rain_tmp                             &
,xcldsiphm_tmp,xdrzsiphm_tmp                                            &
,xrimecld_tmp,xrimedrz_tmp                                              &
,xaggrselfpris_tmp,xaggrselfsnow_tmp,xaggrpspris_tmp,xaggrpssnow_tmp  &
,xrimerain_tmp

!For imbudget>=2
real, dimension(nzpmax) :: xinuchomr,xinuccontr,xinucifnr,xinuchazr     &
,xinuchomc,xinuccontc,xinucifnc,xinuchazc                               &
,xvapcld,xvaprain,xvappris,xvapsnow                                     &
,xvapaggr,xvapgrau,xvaphail,xvapdriz                                    &
,xevapcld,xevaprain,xevappris,xevapsnow                                 &
,xevapaggr,xevapgrau,xevaphail,xevapdriz                                &
,xmeltpristhm,xmeltsnowthm,xmeltaggrthm,xmeltgrauthm,xmelthailthm      &
,xmeltpriscol,xmeltsnowcol,xmeltaggrcol,xmeltgraucol,xmelthailcol      &
,xrimecldsnow,xrimecldaggr,xrimecldgrau,xrimecldhail                    &
,xrimedrzsnow,xrimedrzaggr,xrimedrzgrau,xrimedrzhail                    &
,xrimerainpris,xrimerainsnow,xrimerainaggr,xrimeraingrau,xrimerainhail &
,xmeltpriscol_tmp,xmeltsnowcol_tmp,xmeltaggrcol_tmp                      &
,xmeltgraucol_tmp,xmelthailcol_tmp                                        &
,xrimecldsnow_tmp,xrimecldaggr_tmp,xrimecldgrau_tmp,xrimecldhail_tmp    &
,xrimedrzsnow_tmp,xrimedrzaggr_tmp,xrimedrzgrau_tmp,xrimedrzhail_tmp    &
,xrimerainpris_tmp,xrimerainsnow_tmp,xrimerainaggr_tmp                   &
,xrimeraingrau_tmp,xrimerainhail_tmp
!Rime splinters and new hailstones (imbudget>=2): number [#/kg] and mass
![kg/kg] made during one step
real, dimension(nzpmax) :: xsipnum,xsipmass,xhnewn                    &
,xhnewnpris,xhnewnsnow,xhnewnaggr,xhnewngrau,xhnewnrime              &
,xhnewmpris,xhnewmsnow,xhnewmaggr,xhnewmgrau,xhnewmrime
!New graupel (imbudget>=2): number [#/kg] and mass [kg/kg] made during one
!step, by every route and by route
real, dimension(nzpmax) :: xgnewn                                     &
,xgnewnpris,xgnewnsnow,xgnewnaggr,xgnewnrime                         &
,xgnewmpris,xgnewmsnow,xgnewmaggr,xgnewmrime
!Pristine ice -> snow conversion by vapor growth (psxfer), imbudget>=2:
!mass, pristine number lost and snow number gained during one step
real, dimension(nzpmax) :: xpsxferm,xpsxfernpris,xpsxfernsnow

!For imbudget>=3
real, dimension(nzpmax) :: xdust1cldr,xdust2cldr,xdust1drzr,xdust2drzr
real, dimension(nzpmax) :: xregen1cldr,xregen2cldr,xregen1drzr,xregen2drzr

!Aerosol returned to the two regenerated-aerosol categories by evaporation,
!per column: number (#/kg) and mass (kg/kg) for the small (1) and large (2)
!regenerated modes. vapflux() fills these; copyback() adds them to
!regen_aero*_nr/_mr, which adj1() also writes. Both sites feed one rate.
!These are the only budget work vectors NOT gated by the imbudget level in
!their own right: they also require ICCNLEV>=2, because the regenerated
!categories do not exist below that.
real, dimension(nzpmax) :: xregenaero1n,xregenaero1m,xregenaero2n,xregenaero2m

!******Variables Needed for BUBBLE SIMULATION ******************************
integer :: ibubble,ibubgrd,ibdxia,ibdxiz,ibdyja,ibdyjz,ibdzk1,ibdzk2
real :: bthp,brtp

!******Variables for NEW FLUX FORCING SYSTEM ************************************
integer, parameter :: max_flux_forcings = 10
integer :: nflux_forcings  ! Number of flux forcings to apply (0-10)

! Per-forcing parameters (dimensioned by max_flux_forcings)
integer, dimension(max_flux_forcings) :: iflux_grid      ! Grid number
integer, dimension(max_flux_forcings) :: iflux_xia       ! X start grid point
integer, dimension(max_flux_forcings) :: iflux_xiz       ! X end grid point
integer, dimension(max_flux_forcings) :: iflux_yja       ! Y start grid point
integer, dimension(max_flux_forcings) :: iflux_yjz       ! Y end grid point
integer, dimension(max_flux_forcings) :: iflux_k_atten   ! K level for e-folding height
real, dimension(max_flux_forcings)    :: flux_amp_wm2    ! Heating amplitude (W/m²)
integer, dimension(max_flux_forcings) :: iflux_tstart    ! Start time (s)
integer, dimension(max_flux_forcings) :: iflux_tmax      ! Max time (s)
integer, dimension(max_flux_forcings) :: iflux_tdecay    ! Decay start time (s)
integer, dimension(max_flux_forcings) :: iflux_tend      ! End time (s)
integer, dimension(max_flux_forcings) :: iflux_randpert  ! Random perturbations (0=off, 1=on)
real, dimension(max_flux_forcings)    :: flux_randamp    ! Random pert amplitude (K)

!******Variables Needed for CONVERGENCE FORCING ****************************
integer :: iconv,icongr,icicent,icjcent,icvert,ickmax,ickcent
real :: cxrad,cyrad,czrad,cdivmax,ctau,ctmax

!******Variables Needed for CCN nucleation and restore *********************
integer :: iccnlev,ic
real :: cin_max,ccn1_max,ccn2_max,ccn3_max,dust1_max,dust2_max,saltf_max,saltj_max &
 ,salts_max,enxferratio,rxferratio,ccnmass,ccnnum,rxtemp,cxtemp,fracmass &
 ,cxloss,concen_nuc,aeromass,rg,rhosol,cldrat,epsil,ant,rcm,rmlar,rmsma &
 ,power,scnmass,dcnmass,dinmass,abc1_max,abc2_max,rcnmass,rinmass
real, dimension(nzpmax) :: nifn

!Tracking total aerosol mass, immersion freezing number in hydrometeors cats
real, dimension(nzpmax,ncat) :: cnmhx,immerhx,snmhx,dnmhx,dinhx,rnmhx,rinhx
real, dimension(ncat) :: pcpraerox,accpaerox,pcprdustx,accpdustx &
                       ,pcprregenx,accpregenx
real, dimension(nzpmax) :: ifnnucx,total_in

!Number of bins in lognormal aerosol distribution
!If you change itbin, you need to recheck its use in micro
!Current rg thresholds are set for itbin of 100
integer, parameter :: itbin=100
real, dimension(itbin) :: binrad,smass,ccncon,ccnmas

!Solubility fraction (epsilon)
integer,parameter :: maxeps=7
real, dimension(maxeps) :: epsfrac
data epsfrac / 0.05,0.1,0.2,0.4,0.6,0.8,1.0 /

!Median radii (meters) for CCN
integer, parameter :: maxrg=9
real, dimension(maxrg) :: rg_ccn
data rg_ccn / 0.001e-6, 0.005e-6, 0.010e-6, 0.020e-6, 0.040e-6 &
             ,0.080e-6 ,0.160e-6, 0.480e-6, 0.960e-6 /

!Number of current cloud droplets for nucleation fraction (#/mg)
integer, parameter :: maxnumdrop=10
real, dimension(maxnumdrop) :: numdrop
data numdrop /0.,50.,100.,250.,500.,1000.,1500.,2000.,3000.,4000./

!Number of aerosol species being used & Ice nuclei arrays
!Make sure you change both if you alter number of species
!Each category can have the soluble component be either
!Ammonium sulfate (NH4-2SO4) or Sodium chloride (NaCl)
! 1 = CCN mode 1
! 2 = CCN mode 2
! 3 = CCN mode 3
! 4 = Small mode mineral dust (soluble coating)
! 5 = Large mode mineral dust (soluble coating)
! 6 = Film mode sea salt
! 7 = Jet mode sea salt
! 8 = Spume mode sea salt
! 9 = Sub-micron radius regenerated mixed aerosols
! 10= Super-micron radius regenerated mixed aerosols
integer :: acat
integer, parameter :: aerocat=12
real, dimension(nzpmax) :: cifnx
real, dimension(nzpmax,2) :: regenmas
real, dimension(nzpmax,aerocat) :: totifnn,totifnm,aerocon,aeromas
real, dimension(aerocat) :: aero_rhosol,aero_epsilon,aero_medrad &
      ,aero_sigma,aero_rg2rm,aero_rg,aero_vap,aero_ratio
integer, dimension(aerocat) :: iaero_chem,aero_vanthoff

!Minimum aerosol concentration (#/kg) and mass (kg/kg) 
!values for condition statements involving aerosols
real, parameter :: mincon=1.0e-1         &  
                  ,minmas=1.0e-21        &
                  ,maxaero=30000.e6      &
                  ,minmashydro=1.0e-27   &
                  ,minifn=1.0e-14

!Aerosol distribution spectral width (sigma)
!Note: do not change this unless you update cloud nucleation lookup
!tables with parcel model runs using a new sigma. The median radii bins
!in nucleation and pre_nucleation routines (rg, rmsma, rmlar) are also
!specifically set for sigma=1.8. These would need to be updated as well.
data aero_sigma  / 1.80 &       !CCN mode 1 
                  ,1.80 &       !CCN mode 2
                  ,1.80 &       !CCN mode 3
                  ,1.80 &       !small mineral dust
                  ,1.80 &       !large mineral dust
                  ,1.80 &       !salt film mode 
                  ,1.80 &       !salt jet mode 
                  ,1.80 &       !salt spume mode
                  ,1.80 &       !absorbing carbon mode-1
                  ,1.80 &       !absorbing carbon mode-2
                  ,1.80 &       !sub-micro regenerated aerosol (mixed)
                  ,1.80 /       !super-micro regenerated aerosol (mixed)
!Set the relationship between median radius and mean mass radius 
!based on aerosol distribution spectral width
!exp(1.5 * (alog(sigma))**2)
data aero_rg2rm  / 1.6791 &     !CCN mode 1
                  ,1.6791 &     !CCN mode 2
                  ,1.6791 &     !CCN mode 3
                  ,1.6791 &     !small mineral dust
                  ,1.6791 &     !large mineral dust
                  ,1.6791 &     !salt film mode 
                  ,1.6791 &     !salt jet mode 
                  ,1.6791 &     !salt spume mode
                  ,1.6791 &     !absorbing carbon mode-1
                  ,1.6791 &     !absorbing carbon mode-2
                  ,1.6791 &     !sub-micro regenerated aerosol (mixed)
                  ,1.6791 /     !super-micro regenerated aerosol (mixed)

!*********************************************************************
! R.W. Carver's banded sedimentation scheme, defines band number, and 
! banded variables from data derived from Mitchell (1996)
! Last Updated on 03-30-2005
!---------------------------------------------------------------------
! Notes on banded data
! The idea is simple, looking at Mitchell's power-law data, on a 
! log-log scale, we see that vt(diam) is a curve that can be 
! well approximated by a set of power-laws.  The starting point
! for the valid range of each law is given by rc_diam.  For diams <
! the first band cutoff, we just use the data for the first band.  Not
! much of a problem since the first cutoffs are near dmb0
!---------------------------------------------------------------------
integer, parameter :: nband=3,nembfall=40,ndensrtgt=40,maxkfall=4
real, dimension(nband,nhcat) :: bcfvt,bpwvt,bdenpow,bdiam

!Band Data by Habit
               !Small     !Medium   !Large
data bcfvt /   1.26E7,    1.26E7,   234101.5, & ! 1 cloud 
               2032.,     143.9,    143.9,    & ! 2 rain
               3207543.,  72523.,   1538.,    & ! 3 pristine columns
               871.,      27.7,     5.00,     & ! 4 snow columns
               427.3,     16.1,     3.26,     & ! 5 aggregates
               22133.2,   332.4,    34.9,     & ! 6 graupel
               256914.,   2183.,    152.1,    & ! 7 hail
               106861.,   106861.,  20801.,   & ! 8 pristine hex
               74256.,    754,      56.4,     & ! 9 pristine dendrites (fix)
               37880.,    37880.,   1617.9,   & ! 10 pristine needles
               183098.,   183098.,  6239.,    & ! 11 pristine rosette
               968.1,     30.08,    5.33,     & ! 12 snow hex
               753.9,     56.4,     3.39,     & ! 13 snow dendrites
               1617.,     44.6,     7.26,     & ! 14 snow needles
               6239.,     125.7,    16.3,     & ! 15 snow rosettes
               1.26E7,    1.26E7,   234101.5 /  ! 16 drizzle droplets

data bpwvt /   1.91,      1.91,     1.493,    &
               0.914,     0.497,    0.497,    &
               1.82,      1.42,     1.00,     &
               0.933,     0.484,    0.161,    &
               0.844,     0.416,    0.108,    &
               1.33,      0.786,    0.397,    &
               1.493,     0.914,    0.497,    &
               1.522,     1.522,    1.377,    &
               1.492,     0.978,    0.695,    &
               1.31,      1.31,     0.983,    &
               1.61,      1.61,     1.24,     &
               1.04,      0.563,    0.222,    &
               0.979,     0.695,    0.302,    &
               0.982,     0.522,    0.191,    &
               1.24,      0.716,    0.342,    &
               1.91,      1.91,     1.493 /

data bdenpow / 0.0,       0.0,      0.0,      &
               0.169,     0.362,    0.501,    &
               0.0,       0.0,      0.0,      &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.0,       0.0,      0.0,      &
               0.0,       0.0,      0.0,      &
               0.0,       0.0,      0.0,      &
               0.0,       0.0,      0.0,      &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.169,     0.362,    0.501,    &
               0.0,       0.0,      0.0 /

data bdiam /   15E-6,     25E-6,    71E-6,    &
               275E-6,    1768E-6,  11768E-6, &
               15E-6,     86E-6,    101E-6,   &
               301E-6,    462E-6,   5091E-6,  &
               76E-6,     471E-6,   5820E-6,  &
               99E-6,     422E-6,   3099E-6,  &
               69E-6,     265E-6,   1704E-6,  &
               15E-6,     25E-6,    101E-6,   &
               15E-6,     101E-6,   108E-6,   &
               15E-6,     25E-6,    75E-6,    &
               15E-6,     25E-6,    120E-6,   &
               123E-6,    646E-6,   6314E-6,  &
               101E-6,    108E-6,   789E-6,   &
               75E-6,     410E-6,   4254E-6,  &
               120E-6,    541E-6,   4311E-6,  &
               15E-6,     25E-6,    71E-6 /
!---------------------------------------------------------------
!lcat Species Category
!  1  cloud
!  2  rain
!  3  pristine
!  4  snow
!  5  aggregate
!  6  graupel
!  7  hail
!  8  large cloud droplets
!---------------------------------------------------------------
!---------------------------------------------------------------
!lhcat Habit Category
! 1 cloud
! 2 rain
! 3 pristine columns
! 4 snow columns
! 5 aggregates
! 6 graupel
! 7 hail
! 8 pristine hex
! 9 pristine dendrites
! 10 pristine needles
! 11 pristine rosette
! 12 snow hex
! 13 snow dendrites
! 14 snow needles
! 15 snow rosettes 
! 16 large cloud droplets
!---------------------------------------------------------------

!Audit test harness: column conservation diagnostics (see cons_column_totals
!in mic_misc.f90). Number of microphysics stages and their indices.
integer, parameter :: ncons = 9
integer, parameter :: icons_mean=1,icons_vapor=2,icons_coll=3,icons_melt=4 &
   ,icons_cldnuc=5,icons_icenuc=6,icons_sedim=7,icons_negadj=8
!Hydrometeor mass and number that colxfers deletes when it zeroes a category
integer, parameter :: icons_collzero=9
!Change of column water (kg/m2) and hydrometeor number (#/m2) in each stage
!for the present column; double precision because they are small
!differences of large column totals
real(kind=8), dimension(ncons) :: cons_dw,cons_dn
!Column totals at the start of the present stage
real(kind=8) :: cons_w0,cons_n0
!Air mass per unit area of each level (kg/m2)
real, dimension(nzpmax) :: cons_colwt

END MODULE micphys
