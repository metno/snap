program test_release
  use iso_fortran_env, only: int64
  use releaseML, only: releases, nrelheight, mprel, initialize_release_forecast, remaining_release_counts
  use snapparML, only: ncomp, time_profile, TIME_PROFILE_CONSTANT, TIME_PROFILE_BOMB
  implicit none

  integer(int64) :: particles, plumes
  integer :: i

  ncomp = 2
  nrelheight = 2
  mprel = 200
  time_profile = TIME_PROFILE_CONSTANT

  call initialize_release_forecast(3, 2, 3)
  call check_remaining(0, 0, 0, "unallocated releases")

  allocate(releases(0))
  call initialize_release_forecast(3, 2, 3)
  call check_remaining(0, 0, 0, "empty releases")
  deallocate(releases)

  allocate(releases(2))
  do i = 1, size(releases)
    call set_release(i, real(i - 1) * 3.0)
  enddo
  call initialize_release_forecast(6, 2, 3)
  call check_remaining(0, 1200, 6, "constant profile after step 0")
  call check_remaining(1, 800, 4, "constant profile after step 1")
  call check_remaining(3, 0, 0, "constant profile after last release step")

  call initialize_release_forecast(6, 2, 1)
  call check_remaining(0, 400, 2, "last_release_step cutoff")
  deallocate(releases)

  allocate(releases(1))
  call set_release(1, 0.5)
  time_profile = TIME_PROFILE_BOMB
  call initialize_release_forecast(3, 2, 3)
  call check_remaining(0, 400, 2, "bomb release at scheduled step")
  call check_remaining(1, 0, 0, "bomb release occurs only once")

contains

  subroutine set_release(index, hour)
    integer, intent(in) :: index
    real, intent(in) :: hour

    releases(index)%frelhour = hour
    releases(index)%relbqsec = 1.0
    releases(index)%relradius = 0.0
    releases(index)%relupper = 100.0
    releases(index)%rellower = 0.0
    releases(index)%relstemradius = 0.0
  end subroutine set_release

  subroutine check_remaining(step, expected_particles, expected_plumes, description)
    integer, intent(in) :: step
    integer, intent(in) :: expected_particles, expected_plumes
    character(len=*), intent(in) :: description

    call remaining_release_counts(step, particles, plumes)
    if (particles /= expected_particles .or. plumes /= expected_plumes) then
      print *, "Failed release forecast test: ", description
      print *, "Expected particles/plumes: ", expected_particles, expected_plumes
      print *, "Actual particles/plumes: ", particles, plumes
      error stop 1
    endif
  end subroutine check_remaining

end program test_release
