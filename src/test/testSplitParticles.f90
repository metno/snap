program testSplitParticles
  use releaseML, only: iplume, nplume, npart, mpart, mplume, mprel, nrelheight, releases, &
                       initialize_release_forecast
  use snapparML, only: ncomp, time_profile, TIME_PROFILE_CONSTANT
  use split_particlesML, only: split_particles_allowed
  implicit none

  logical :: allowed

  call initialize_state()
  nplume = 1
  npart = 2
  mpart = 9
  mplume = 10
  iplume(1)%start = 1
  iplume(1)%end = 2
  iplume(1)%ageInSteps = 2
  allowed = split_particles_allowed(2, 2, .false.)
  call expect(allowed, 'allows the next split below limits')

  mpart = 4
  allowed = split_particles_allowed(2, 2, .false.)
  call expect(.not. allowed, 'rejects next split particle total at limit')

  mpart = 9
  mplume = 2
  allowed = split_particles_allowed(2, 2, .false.)
  call expect(.not. allowed, 'rejects next split plume total at limit')

  call initialize_state()
  nplume = 1
  iplume(1)%start = 0
  iplume(1)%end = -1
  iplume(1)%ageInSteps = 2
  mpart = 20
  mplume = 5
  allowed = split_particles_allowed(2, 2, .false.)
  call expect(allowed, 'empty plume splits consume plume but not particle capacity')

  mplume = 2
  allowed = split_particles_allowed(2, 2, .false.)
  call expect(.not. allowed, 'empty plume split respects plume limit')

  call initialize_state()
  ncomp = 1
  mprel = 2
  nrelheight = 1
  time_profile = TIME_PROFILE_CONSTANT
  allocate(releases(2))
  releases(1)%frelhour = 0.0
  releases(2)%frelhour = 4.0
  releases(1)%relbqsec(1, 1) = 1.0
  releases(2)%relbqsec(1, 1) = 1.0
  call initialize_release_forecast(4, 1, 3)

  mpart = 7
  mplume = 4
  allowed = split_particles_allowed(2, 0, .true.)
  call expect(allowed, 'allows when remaining release totals fit')

  mpart = 6
  allowed = split_particles_allowed(2, 0, .true.)
  call expect(.not. allowed, 'rejects remaining release particle equality')

  nplume = 1
  npart = 2
  iplume(1)%start = 1
  iplume(1)%end = 2
  iplume(1)%ageInSteps = 2
  mpart = 11
  mplume = 6
  allowed = split_particles_allowed(2, 0, .true.)
  call expect(allowed, 'does not project later splits')

  mpart = 10
  allowed = split_particles_allowed(2, 0, .true.)
  call expect(.not. allowed, 'rejects current split plus releases at particle limit')

  print *, 'PASS testSplitParticles'

contains

subroutine initialize_state()
  nplume = 0
  npart = 0
  mpart = 100
  mplume = 100
  if (allocated(iplume)) deallocate(iplume)
  allocate(iplume(100))
  if (allocated(releases)) deallocate(releases)
end subroutine initialize_state

subroutine expect(condition, description)
  logical, intent(in) :: condition
  character(len=*), intent(in) :: description

  if (.not. condition) then
    write (*, *) 'FAIL: ', description
    error stop 1
  endif
  write (*, *) 'PASS: ', description
end subroutine expect

end program testSplitParticles
