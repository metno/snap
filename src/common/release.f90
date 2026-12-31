! SNAP: Servere Nuclear Accident Programme
! Copyright (C) 1992-2017   Norwegian Meteorological Institute

! This file is part of SNAP. SNAP is free software: you can
! redistribute it and/or modify it under the terms of the
! GNU General Public License as published by the
! Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.

! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.

! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>.


!> Purpose:  Release one plume of particles
!>
!>           The particles are spread in a cylinder volume if radius>0,
!>     otherwise in a column
module releaseML
  use iso_fortran_env, only: int64
  use snapdimML, only: mcomp
  use snapfldMl, only: total_activity_released
  implicit none
  private

  public release, initialize_release_forecast, remaining_release_counts

!> mrelheight: max. no. of height classes for releases
  integer, parameter, public :: mrelheight = 20

!> type containing release information, such as time of release,
!> amount, release volume etc..
  type, public :: release_t
    !> specified release hours in time profile
    real :: frelhour = -1
    !> release radius in unit meter
    real :: relradius(mrelheight) = -1
    !> release upper height in unit meter
    real :: relupper(mrelheight) = -1
    !> release lower height in unit meter
    real :: rellower(mrelheight) = -1
    !> release radius in unit meter for a mushroom stem
    real :: relstemradius = -1
    !>  radioactive release in unit Bq/sec
    !>
    !>      dimension(1:ncomp,1:nrelheight)
    real :: relbqsec(mcomp,mrelheight) = -1
  end type

  type(release_t), public, allocatable, save :: releases(:)

!> no. of height classes in the run
  integer, save, public :: nrelheight = 1

!> max no. of particles released in each plume
!>
!>             (scaled according to max mass released
!>              and divided between components according to mass)
  integer, save, public :: mprel = 200

!> preset for ::mplume
  integer, parameter :: mplumepre = 50000
!> max. no. of plume releases, can be configured in snap.input
!>
!> should be timesteps (model) * release-heights
  integer, save, public :: mplume = mplumepre

!> type containing plume information
!> i.e. start and end of particles in pdata
!> and age of particles (all particles have same age in plume)
  type, public :: plume_t
    sequence
    !> start number of particles belonging to this plume
    integer :: start
    !> end number of particles belonging to this plume
    integer :: end
    !> age of particle since construction
    integer :: ageInSteps = 0
  end type

!> pointers to first and last particle in each plume
!>
!>            (0,-1 means no particles left in the grid domain)
  type(plume_t), allocatable, save, public :: iplume(:)
!> initial release of radioactivity per component per particle during a plume (plume, running_component)
  real, allocatable, save, public :: plume_release(:,:)

!> no. of released plumes
  integer, save, public :: nplume

!> total no. of particles (in all released plumes)
  integer, save, public :: npart

!> preset for ::mpart
  integer, parameter :: mpartpre = 10000000
!> max. no. of particles, total in all plumes, preset, can be configured in snap.input
  integer, save, public :: mpart = mpartpre

!> seconds since start of run when bomb-release occurs
  integer, save, public :: tpos_bomb = 0

!> output unit for sourceterm file
  integer, public :: iu_sourceterm, isourceterm = 0
  integer(int64), allocatable, save :: released_particles_through_step(:)
  integer(int64), allocatable, save :: released_plumes_through_step(:)

  contains

!> @brief Precomputes configured particle and plume releases through the run.
!> @param[in] final_step Final model timestep.
!> @param[in] nsteps_per_hour Number of model timesteps per hour.
!> @param[in] last_release_step Last timestep on which release() is called.
subroutine initialize_release_forecast(final_step, nsteps_per_hour, last_release_step)
  integer, intent(in) :: final_step, nsteps_per_hour, last_release_step
  integer :: step
  integer(int64) :: particles, plumes

  if (allocated(released_particles_through_step)) deallocate(released_particles_through_step)
  if (allocated(released_plumes_through_step)) deallocate(released_plumes_through_step)
  allocate(released_particles_through_step(0:final_step), released_plumes_through_step(0:final_step))

  do step = 0, final_step
    call release_counts_at_step(step, nsteps_per_hour, last_release_step, particles, plumes)
    released_particles_through_step(step) = particles
    released_plumes_through_step(step) = plumes
  end do

  do step = 1, final_step
    released_particles_through_step(step) = released_particles_through_step(step) + &
      released_particles_through_step(step - 1)
    released_plumes_through_step(step) = released_plumes_through_step(step) + &
      released_plumes_through_step(step - 1)
  end do
end subroutine initialize_release_forecast

!> @brief Returns configured releases remaining after a model timestep.
!> @param[in] current_step Current model timestep; releases at this step have occurred.
!> @param[out] particle_count Number of particles scheduled after current_step.
!> @param[out] plume_count Number of plumes scheduled after current_step.
subroutine remaining_release_counts(current_step, particle_count, plume_count)
  integer, intent(in) :: current_step
  integer(int64), intent(out) :: particle_count, plume_count
  integer :: step

  particle_count = 0_int64
  plume_count = 0_int64
  if (.not. allocated(released_particles_through_step)) return
  step = min(max(current_step, 0), ubound(released_particles_through_step, 1))
  particle_count = released_particles_through_step(ubound(released_particles_through_step, 1)) - &
                   released_particles_through_step(step)
  plume_count = released_plumes_through_step(ubound(released_plumes_through_step, 1)) - &
                released_plumes_through_step(step)
end subroutine remaining_release_counts

!> @brief Counts the particles and plumes released at one model timestep.
!> @param[in] istep Model timestep to count.
!> @param[in] nsteps_per_hour Number of model timesteps per hour.
!> @param[in] last_release_step Last timestep on which release() is called.
!> @param[out] particle_count Number of particles added at istep.
!> @param[out] plume_count Number of plumes added at istep.
subroutine release_counts_at_step(istep, nsteps_per_hour, last_release_step, particle_count, plume_count)
  use snapparML, only: ncomp, time_profile, TIME_PROFILE_BOMB
  integer, intent(in) :: istep, nsteps_per_hour, last_release_step
  integer(int64), intent(out) :: particle_count, plume_count
  integer :: nt, n, ih, particles_per_component
  real :: relbq(ncomp), radius, hupper, hlower, stemradius

  particle_count = 0_int64
  plume_count = 0_int64
  if (.not. allocated(releases) .or. nsteps_per_hour < 1) return
  if (istep > last_release_step) return
  if (size(releases) == 0) return ! avoid accessing an empty array
  if (istep < nint(releases(1)%frelhour * real(nsteps_per_hour))) return
  if (time_profile /= TIME_PROFILE_BOMB) then
    if (istep >= nint(releases(size(releases))%frelhour * real(nsteps_per_hour))) return
  endif

  nt = 1
  do n = 2, size(releases)
    if (nint(releases(n)%frelhour * real(nsteps_per_hour)) <= istep) nt = n
  end do
  if (time_profile == TIME_PROFILE_BOMB) then
    if (nint(releases(nt)%frelhour * real(nsteps_per_hour)) <= istep - 1) return
  endif

  particles_per_component = 0
  if (ncomp > 0) particles_per_component = nint(real(mprel) / real(ncomp))
  do ih = 1, nrelheight
    call release_profile_values(istep, nsteps_per_hour, nt, ih, relbq, radius, hupper, hlower, stemradius)
    do n = 1, ncomp
      if (particles_per_component > 0 .and. relbq(n) > 0.0) then
        particle_count = particle_count + int(particles_per_component, int64)
      endif
    end do
    plume_count = plume_count + 1_int64
  end do
end subroutine release_counts_at_step

!> @brief Evaluates a release-profile point using release() interpolation rules.
!> @param[in] istep Model timestep to evaluate.
!> @param[in] nsteps_per_hour Number of model timesteps per hour.
!> @param[in] nt Active release-profile point.
!> @param[in] ih Release height index.
!> @param[out] relbq Component release rates at istep.
!> @param[out] radius Release radius.
!> @param[out] hupper Upper release height.
!> @param[out] hlower Lower release height.
!> @param[out] stemradius Mushroom stem radius.
subroutine release_profile_values(istep, nsteps_per_hour, nt, ih, relbq, radius, hupper, hlower, stemradius)
  use snapparML, only: ncomp, time_profile, TIME_PROFILE_LINEAR
  integer, intent(in) :: istep, nsteps_per_hour, nt, ih
  real, intent(out) :: relbq(ncomp), radius, hupper, hlower, stemradius
  real :: c1, c2, c3, rt1, rt2

  if (time_profile == TIME_PROFILE_LINEAR .and. nt < size(releases)) then
    c1 = releases(nt)%frelhour * nsteps_per_hour
    c2 = releases(nt + 1)%frelhour * nsteps_per_hour
    c3 = istep
    rt1 = (c2 - c3) / (c2 - c1)
    rt2 = (c3 - c2) / (c2 - c1)
    relbq = releases(nt)%relbqsec(1:ncomp, ih) * rt1 + &
            releases(nt + 1)%relbqsec(1:ncomp, ih) * rt2
    radius = releases(nt)%relradius(ih) * rt1 + releases(nt + 1)%relradius(ih) * rt2
    hupper = releases(nt)%relupper(ih) * rt1 + releases(nt + 1)%relupper(ih) * rt2
    hlower = releases(nt)%rellower(ih) * rt1 + releases(nt + 1)%rellower(ih) * rt2
    stemradius = releases(nt)%relstemradius * rt1 + releases(nt + 1)%relstemradius * rt2
  else
    relbq = releases(nt)%relbqsec(1:ncomp, ih)
    radius = releases(nt)%relradius(ih)
    hupper = releases(nt)%relupper(ih)
    hlower = releases(nt)%rellower(ih)
    stemradius = releases(nt)%relstemradius
  endif
end subroutine release_profile_values

subroutine release(istep,nsteph,tf1,tf2,tnow,ierror)
  USE iso_fortran_env, only: error_unit
  USE particleML, only: pdata
  USE snapgrdML, only: gparam, vlevel, alevel, ahalf, blevel, bhalf
  USE snapfldML, only: xm, ym, t1, t2, ps1, ps2
  USE snapparML, only: time_profile, ncomp, nparnum, run_comp, &
      iparnum, &
      TIME_PROFILE_BOMB
  USE snapposML, only: irelpos, release_positions
  USE snaptabML, only: g, exner
  USE snapdimML, only: nx, ny, nk
  USE snapdebug, only: iulog

  integer, intent(in) :: istep, nsteph
  real, intent(in) :: tf1, tf2, tnow
  integer, intent(out) :: ierror

!..local
  integer :: ih,i,j,n,k,m,nprel,nt,npar1,numradius,nrad,mo
  integer, allocatable :: nrel(:), nrel2(:,:)
  real ::    x,y,dxgrid,dygrid,dx,dy,xrand,yrand,zrand,twodx,twody
  real ::    rt1,rt2,dxx,dyy,c1,c2,c3,c4,tstep,mtstep
  real :: ps,th,p,pihu,pih,pif,hhu,h1,h2,h,vlev
  real, parameter :: pi = 4*atan(1.0)
  real, parameter :: ginv =  1.0/g
  real ::    e,a,b,c,ecos,esin,s,gcos,gsin,rcos,smax,b2,en,en2
  real ::    radius,hlower,hupper,stemradius
  real :: volume1,volume2
  real, allocatable :: relbq(:),pbq(:)
  real ::    hlevel(nk)
  real ::    hlower2(2),hupper2(2),radius2(2)
  real :: rad_ ! dummy param

!..for random number functions
  real :: rnd(3)


! todo for reading multi-layer, many-timesteps emissions from a file
! format: starttime, stoptime, hlower, hupper, radius, componentId, Emissions (kg/s)

! a) know total emissions per component (same total # of model-particles / component emitted, but with a scaling factor of total amount)
!   -> reloop once over complete file
! b) find correct timestep in file (linear)
! c) loop over all heights, set hlower, hupper, radius, nrel(m), pbq(m) (m=components)
! d) reuse existing code


  ierror = 0
  allocate( nrel(ncomp), nrel2(ncomp,2), relbq(ncomp), pbq(ncomp) )

  ! Release may occur first after simulation start
  if (istep < nint(releases(1)%frelhour*nsteph)) then
    return
  endif

  mtstep = 3600./float(nsteph) ! Model timestep
  if(time_profile == TIME_PROFILE_BOMB) then
  !..single bomb release
    tstep=1.
  else
    if (istep >= nint(releases(size(releases))%frelhour*nsteph)) then
      return
    endif
    tstep=3600./float(nsteph)
  end if


  nt=1
  do n=2,size(releases)
    if(nint(releases(n)%frelhour*nsteph) <= istep) nt=n
  end do
  if (time_profile == TIME_PROFILE_BOMB) then
    if (nint(releases(nt)%frelhour*nsteph) <= istep - 1) return
  endif


! loop over all heights
  do ih=1,nrelheight

    call release_profile_values(istep, nsteph, nt, ih, relbq, radius, hupper, hlower, stemradius)

    nprel=0
    do m=1,ncomp
    ! Number of particles equal for each component, but not Bq
      nrel(m)=nint(float(mprel)/float(ncomp))
      if(nrel(m) > 0 .and. relbq(m) > 0) then
        pbq(m)= relbq(m)*tstep/float(nrel(m))
        nprel= nprel + nrel(m)
      else
        nrel(m)= 0
        pbq(m)=0.
      end if
    end do

  !################################################################
  !      if(mod(istep,nsteph).eq.0) then
    do m=1,ncomp
    ! c	  write(error_unit,*) 'release comp,num,bq:',m,nrel(m),pbq(m)
      write(iulog,*) 'release comp,num,bq:',m,nrel(m),pbq(m)
    end do

    do m=1,ncomp
      mo = run_comp(m)%defined%to_output
      total_activity_released(mo) = total_activity_released(mo) + nrel(m)*pbq(m)
    end do
  ! c	write(error_unit,*) 'nprel: ',nprel
    write(iulog,*) 'nprel: ',nprel
  !      end if
  !################################################################

    if (nplume+1 > mplume) then
      write(error_unit,*) "Out of space for plumes"
      write(iulog,*) "Out of space for plumes"
      ierror=1
      return
    end if
    if (npart+nprel > mpart) then
      write(error_unit,*) "Out of space for particles"
      write(iulog,*) "Out of space for particles"
      ierror=1
      return
    end if

    npar1= npart+1

  !---------------------------------------------------

    x= release_positions(irelpos)%grid_x
    y= release_positions(irelpos)%grid_y

  !..compute height in model (eta/sigma) levels

    rt1=(tf2-tnow)/(tf2-tf1)
    rt2=(tnow-tf1)/(tf2-tf1)
    i= int(x)
    j= int(y)
    dxx=x-i
    dyy=y-j
    c1=(1.-dyy)*(1.-dxx)
    c2=(1.-dyy)*dxx
    c3=dyy*(1.-dxx)
    c4=dyy*dxx

    ps= rt1*(c1*ps1(i,j)  +c2*ps1(i+1,j) &
    +c3*ps1(i,j+1)+c4*ps1(i+1,j+1)) &
    +rt2*(c1*ps2(i,j)  +c2*ps2(i+1,j) &
    +c3*ps2(i,j+1)+c4*ps2(i+1,j+1))

    pihu=  exner(ps)

    hlevel(1)= 0.
    hhu= 0.

    do k=2,nk

      th= rt1*(c1*t1(i,j,  k)+c2*t1(i+1,j,  k) &
      +c3*t1(i,j+1,k)+c4*t1(i+1,j+1,k)) &
      +rt2*(c1*t2(i,j,  k)+c2*t2(i+1,j,  k) &
      +c3*t2(i,j+1,k)+c4*t2(i+1,j+1,k))

      p=ahalf(k)+bhalf(k)*ps
      pih= exner(p)

      p=alevel(k)+blevel(k)*ps
      pif= exner(p)

      h1=hhu
      h2=h1 + th*(pihu-pih)*ginv
      hlevel(k)= h1 + (h2-h1)*(pihu-pif)/(pihu-pih)

      hhu= h2
      pihu=pih

    end do

    if (hupper > hlevel(nk)) hupper= hlevel(nk)

  !---------------------------------------------------

  !..release types:
  !..1) one coloumn
  !..2) one cylinder
  !..3) two cylinders, mushroom (upside/down mushroom is possible!)

    if(stemradius <= 0. .OR. hlower < 1. .OR. radius <= 0.)then

      numradius=1
      hlower2(1)=hlower
      hupper2(1)=hupper
      radius2(1)=radius

      do m=1,ncomp
        nrel2(m,1)=nrel(m)
      end do

    else

      numradius=2
      hlower2(1)=0.
      hupper2(1)=hlower
      radius2(1)=stemradius
      hlower2(2)=hlower
      hupper2(2)=hupper
      radius2(2)=radius

      volume1=pi * stemradius**2 * hlower
      volume2=pi * radius**2 * (hupper - hlower)

      do m=1,ncomp
        nrel2(m,1)= nint(nrel(m)*volume1/(volume1+volume2))
        nrel2(m,2)= nrel(m)-nrel2(m,1)
      end do

    end  if

  !---------------------------------------------------

  !++++++++++++++++++++++++++++++++++++++++++
    do nrad=1,numradius
    !++++++++++++++++++++++++++++++++++++++++++

      radius=radius2(nrad)
      hlower=hlower2(nrad)
      hupper=hupper2(nrad)

      dxgrid= gparam(7)
      dygrid= gparam(8)
      dx= abs(radius/(dxgrid/xm(i,j)))
      dy= abs(radius/(dygrid/ym(i,j)))

      if (x-dx < 1.01 .OR. x+dx > nx-0.01 .OR. &
      y-dy < 1.01 .OR. y+dy > ny-0.01) then
        write(error_unit,*) 'RELEASE ERROR: Bad position'
        write(iulog,*) 'RELEASE ERROR: Bad position'
        ierror=1
        return
      end if

      twodx= 2.*dx
      twody= 2.*dy


    !----------------------------------------------
      if (dx > 0.001 .AND. dy > 0.001) then
      !----------------------------------------------

      !..want an uniform spread in x,y,z within a real cylinder,
      !..i.e. usually an ellipse in the model grid
      !..(ellipse code from DIANA diFieldEdit.cc FieldEdit::editWeight,
      !.. and is probably more general than needed here (axis in x/y direction))

        if (dx >= dy) then
          e= sqrt(1.-(dy*dy)/(dx*dx))
        else
          e= sqrt(1.-(dx*dx)/(dy*dy))
        end if
        a= sqrt(dx*dx+dy*dy)
        b= a*sqrt(1.-e*e)
        c= 2.*sqrt(max(a*a-b*b, 0.0)) ! keep (a*a >= b*b) through optimisation pass
        ecos= dx/a
        esin= dy/a
        en=   0.5*c/a
        en2=  en*en
        b2=   b*b

        do m=1,ncomp

          nprel= npart+nrel2(m,nrad)

          do while (npart < nprel)

          !..the rand function returns random real numbers between 0.0 and 1.0
            call random_number(rnd)
            xrand=rnd(1)
            yrand=rnd(2)
            zrand=rnd(3)

            dx= twodx*(xrand-0.5)
            dy= twody*(yrand-0.5)

            s= sqrt(dx*dx + dy*dy)
            gcos= dx/s
            gsin= dy/s
            rcos= gcos*ecos + gsin*esin
            smax= sqrt(b2/(1.-en2*rcos*rcos))

            if(s <= smax) then

              h= hlower + (hupper-hlower)*zrand
              k= 2
              do while (k < nk .AND. h > hlevel(k))
                k=k+1
              end do
              vlev= vlevel(k-1) + (vlevel(k)-vlevel(k-1)) &
              *(h-hlevel(k-1))/(hlevel(k)-hlevel(k-1))

              npart=npart+1
              pdata(npart)%x= x+dx
              pdata(npart)%y= y+dy
              pdata(npart)%z= vlev
              rad_ = pdata(npart)%set_rad(pbq(m))
              pdata(npart)%grv= 0
              pdata(npart)%icomp = run_comp(m)%to_defined
            !..an unique particle identifier (for testing...)
              nparnum=nparnum+1
              iparnum(npart)=nparnum

            end if

          end do

        end do

      !----------------------------------------------
      else
      !----------------------------------------------

      !..distribution in a column (radius=0)

        do m=1,ncomp

          nprel= nrel2(m,nrad)

          do n=1,nprel

          !..the rand function returns random real numbers between 0.0 and 1.0
          !                zrand=rand()
            call random_number(zrand)

            h= hlower + (hupper-hlower)*zrand
            k= 2
            do while (k < nk .AND. h > hlevel(k))
              k=k+1
            end do
            vlev= vlevel(k-1) + (vlevel(k)-vlevel(k-1)) &
            *(h-hlevel(k-1))/(hlevel(k)-hlevel(k-1))

            npart=npart+1
            pdata(npart)%x= x
            pdata(npart)%y= y
            pdata(npart)%z= vlev
            rad_ =  pdata(npart)%set_rad(pbq(m))
            pdata(npart)%icomp = run_comp(m)%to_defined
          !..an unique particle identifier (for testing...)
            nparnum=nparnum+1
            iparnum(npart)=nparnum

          end do

        end do

      !----------------------------------------------
      end if
    !----------------------------------------------

    !++++++++++++++++++++++++++++++++++++++++++
    !.....end do nrad=1,numradius
    end do
  !++++++++++++++++++++++++++++++++++++++++++

    do n=1,ncomp
      run_comp(n)%totalbq = run_comp(n)%totalbq + pbq(n)*nrel(n)
      run_comp(n)%numtotal = run_comp(n)%numtotal + nrel(n)
    !------------------ LOG
      write(iulog,*) 'comp,totalbq,numtotal: ', &
      n, run_comp(n)%totalbq, run_comp(n)%numtotal
    end do
    if (isourceterm == 1) then
      do n=1,ncomp
      !------------------ SOURCETERM
        10 FORMAT(I7,A1,I7,A1,A15,A1,F8.3,A1,F8.3,A1,ES11.5)
        write (iu_sourceterm, 10) INT((istep)*(mtstep)),",", INT((istep+1)*(mtstep)),",", &
        run_comp(n)%defined%compname,",", hlower, ",", hupper, ",", pbq(n)*nrel(n)
      end do
    end if

  ! c	write(error_unit,*) 'nparnum: ',nparnum
    write(iulog,*) 'nparnum: ',nparnum
  !      end if
  !################################################################

    nplume=nplume+1
    iplume(nplume)%start = npar1
    iplume(nplume)%end = npart
    do n=1,ncomp
      plume_release(nplume, n) = pbq(n)
    end do
  !.....end do ih=1,nrelheight
  end do

  write(iulog,*) '*RELEASE*  plumes,particles: ',nplume,npart
!#######################################################################
!     write(error_unit,*) '*RELEASE*  plumes,particles: ',nplume,npart
!#######################################################################

  ierror= 0

  return
end subroutine release
end module releaseML
