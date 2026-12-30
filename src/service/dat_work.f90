module dat_work
    !! Work in the background with threads and a budget of its own, so that
    !! answers do not wait for it. The program gives a step that does a small
    !! part of the work, best some milliseconds. Between two steps a thread
    !! rests as long as its share of the time demands.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: background_start, background_t, background_wait, bell_ring, bell_t, bell_wait, &
        lock_give, lock_t, lock_take
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    implicit none
    private

    public :: work_start, work_ring, work_press, work_stop, work_step

    integer(int64), parameter :: SECOND = 1000000000
    real, parameter :: LEAST = 0.05

    abstract interface
        subroutine work_step(context, thread, has_more)
            !! `thread` is a number from 1 on. Without `has_more` the thread
            !! waits for `work_ring`, or for a second.
            import :: c_ptr
            type(c_ptr), intent(in) :: context
            integer, intent(in) :: thread
            logical, intent(out) :: has_more
        end subroutine work_step
    end interface

    type :: hand_t
        type(work_t), pointer :: work => null()
        integer :: number = 0
        type(background_t) :: thread
    end type hand_t

    type, public :: work_t
        !! Stays at its place in memory between `work_start` and `work_stop`.
        private
        type(lock_t) :: lock
        type(bell_t) :: bell
        procedure(work_step), pointer, nopass :: step => null()
        type(c_ptr) :: context = c_null_ptr
        real :: share = 1, pressure = 1
        logical :: is_ending = .false.
        type(hand_t), allocatable :: hands(:)
    end type work_t

contains

    subroutine work_start(work, step, context, status, threads, share)
        !! `share` is the part of its time that each thread may work, from 0 to
        !! 1.
        type(work_t), intent(inout), target :: work
        procedure(work_step) :: step
        type(c_ptr), intent(in) :: context
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: threads
        real, intent(in), optional :: share
        integer :: k, n

        work%step => step
        work%context = context
        work%is_ending = .false.
        if (present(share)) work%share = min(1.0, max(LEAST, share))
        n = 1
        if (present(threads)) n = max(1, threads)
        allocate (work%hands(n))
        do k = 1, n
            work%hands(k)%work => work
            work%hands(k)%number = k
            call background_start(work%hands(k)%thread, go_on, c_loc(work%hands(k)), status)
            if (.not. status%ok()) then
                call work_stop(work)
                return
            end if
        end do
    end subroutine work_start

    recursive subroutine go_on(context)
        type(c_ptr), intent(in) :: context
        type(hand_t), pointer :: hand
        integer(int64) :: began
        logical :: has_more, is_ending
        real :: share

        call c_f_pointer(context, hand)
        associate (work => hand%work)
            do
                began = time_steady()
                call work%step(work%context, hand%number, has_more)
                call lock_take(work%lock)
                share = work%share*work%pressure
                if (.not. has_more) then
                    if (.not. work%is_ending) call bell_wait(work%bell, work%lock, SECOND)
                else if (share < 1) then
                    call rest(work, int(real(time_steady() - began)*(1/share - 1), int64))
                end if
                is_ending = work%is_ending
                call lock_give(work%lock)
                if (is_ending) exit
            end do
        end associate
    end subroutine go_on

    subroutine rest(work, time)
        !! With the lock. A ring does not shorten it, only the end.
        type(work_t), intent(inout) :: work
        integer(int64), intent(in) :: time
        integer(int64) :: until, now

        now = time_steady()
        until = now + time
        do while (now < until .and. .not. work%is_ending)
            call bell_wait(work%bell, work%lock, until - now)
            now = time_steady()
        end do
    end subroutine rest

    subroutine work_ring(work)
        !! There is something to do.
        type(work_t), intent(inout) :: work

        call lock_take(work%lock)
        call bell_ring(work%bell, for_all=.true.)
        call lock_give(work%lock)
    end subroutine work_ring

    subroutine work_press(work, is_late)
        !! Once in a second: if answers come late, the work gets half of its
        !! time, else step by step all of it again.
        type(work_t), intent(inout) :: work
        logical, intent(in) :: is_late

        call lock_take(work%lock)
        if (is_late) then
            work%pressure = max(LEAST, work%pressure/2)
        else
            work%pressure = min(1.0, 1.25*work%pressure)
        end if
        call lock_give(work%lock)
    end subroutine work_press

    subroutine work_stop(work)
        !! Returns after the present steps.
        type(work_t), intent(inout) :: work
        integer :: k

        if (.not. allocated(work%hands)) return
        call lock_take(work%lock)
        work%is_ending = .true.
        call bell_ring(work%bell, for_all=.true.)
        call lock_give(work%lock)
        do k = 1, size(work%hands)
            call background_wait(work%hands(k)%thread)
        end do
        deallocate (work%hands)
    end subroutine work_stop

end module dat_work
