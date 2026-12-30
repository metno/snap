! SNAP: Servere Nuclear Accident Programme
! Copyright (C) 1992-2020   Norwegian Meteorological Institute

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

module split_particlesML
  implicit none
  private

  public split_particles, split_particles_allowed

  contains

!> @brief Checks the currently eligible splits and remaining release totals.
!>
!> Later splits are reconsidered when they become eligible. Future releases
!> are included from their precomputed profile counts.
!> @param[in] split_interval Split interval in model timesteps.
!> @param[in] current_step Current zero-based model timestep.
!> @param[in] release_enabled Whether release() may create further plumes.
!> @return True if these splits and remaining releases stay below both limits.
logical function split_particles_allowed(split_interval, current_step, release_enabled) result(allowed)
  use iso_fortran_env, only: int64
  use releaseML, only: iplume, nplume, npart, mpart, mplume, remaining_release_counts

  integer, intent(in) :: split_interval, current_step
  logical, intent(in) :: release_enabled
  integer :: npl
  integer(int64) :: projected_particles, projected_plumes
  integer(int64) :: split_particles, split_plumes, release_particles, release_plumes

  allowed = .false.
  if (split_interval <= 0) return

  split_particles = 0_int64
  split_plumes = 0_int64
  do npl = 1, nplume
    if (modulo(iplume(npl)%ageInSteps, split_interval) /= 0) cycle
    split_plumes = split_plumes + 1_int64
    if (iplume(npl)%start > 0 .and. iplume(npl)%end >= iplume(npl)%start) then
      split_particles = split_particles + int(iplume(npl)%end - iplume(npl)%start + 1, int64)
    endif
  end do

  release_particles = 0_int64
  release_plumes = 0_int64
  if (release_enabled) call remaining_release_counts(current_step, release_particles, release_plumes)
  projected_particles = int(npart, int64) + split_particles + release_particles
  projected_plumes = int(nplume, int64) + split_plumes + release_plumes
  allowed = projected_particles < int(mpart, int64) .and. projected_plumes < int(mplume, int64)

end function split_particles_allowed

!> split particles after configurable number of steps to
!> to be able to start with few particles close to the
!> the source and double number after some transport to
!> cover enough cells
!> content of particle is split between the old and new
!> particle, but the new particle is allocated to a new
!> plume
subroutine split_particles(split_particle_after_step)
  USE iso_fortran_env, only: error_unit
  USE snapdebug, only: iulog, idebug
  USE snapparML, only: ncomp
  USE particleML, only: pdata
  USE releaseML, only: iplume, plume_release, nplume, mplume, npart, mpart

  !> number of timesteps before a particle will be split
  integer, intent(IN) :: split_particle_after_step
  integer :: n, np, npl, nplume_old
  real :: removed

  nplume_old = nplume

  do npl = 1, nplume_old
    if (modulo(iplume(npl)%ageInSteps, split_particle_after_step) /= 0) then
      cycle ! no split needed yet
    end if
    if (nplume >= mplume) then
      if (idebug >= 1) write(iulog,*) 'too many plumes, stop splitting'
      return
    end if
    nplume = nplume + 1
    iplume(nplume)%start = 0
    iplume(nplume)%end = -1
    iplume(nplume)%ageInSteps = iplume(npl)%ageInSteps
    do n = 1, ncomp
      plume_release(npl, n) = plume_release(npl, n) / 2. ! plume split 
      plume_release(nplume, n) = plume_release(npl, n)
    end do
    do np = iplume(npl)%start, iplume(npl)%end
      if (npart >= mpart) then
        if (idebug >= 1) write(iulog,*) 'too many particles, stop splitting'
        return
      end if
      ! split particles, add one to the new plume at the end
      npart = npart + 1
      iplume(nplume)%end = npart
      if (iplume(nplume)%start .eq. 0) then
        iplume(nplume)%start = npart
      end if

      removed = pdata(np)%scale_rad(0.5)
      pdata(npart) = pdata(np)
    end do
  end do

end subroutine split_particles
end module split_particlesML
