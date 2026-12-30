module dat_guard
    !! A limit for attempts, for example of logins from one address. Each key,
    !! a text, has a bucket that takes `burst` attempts and gets one back every
    !! `pause` seconds. The table has a fixed size, so nobody can fill the
    !! memory. Two keys may share a bucket, which only makes the limit
    !! stricter.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: fnv1a_string
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_t
    use fortstd_system, only: random_name, time_steady
    implicit none
    private

    public :: guard_allows, guard_forgive

    integer, parameter :: BUCKETS = 65536

    type, public :: guard_t
        private
        type(lock_t) :: lock
        character(len=16) :: secret = ''
        real :: level(0:BUCKETS - 1) = 0            ! attempts that still count
        integer(int64) :: time(0:BUCKETS - 1) = 0
    end type guard_t

contains

    logical function guard_allows(guard, key, burst, pause)
        !! Counts the attempt if it is allowed.
        type(guard_t), intent(inout) :: guard
        character(len=*), intent(in) :: key
        integer, intent(in) :: burst
        real, intent(in) :: pause
        integer(int64) :: now
        integer :: k

        now = time_steady()
        call lock_take(guard%lock)
        k = bucket(guard, key)
        guard%level(k) = max(0.0, guard%level(k) - real(now - guard%time(k))/(1e9*pause))
        guard%time(k) = now
        guard_allows = guard%level(k) + 1 <= burst
        if (guard_allows) guard%level(k) = guard%level(k) + 1
        call lock_give(guard%lock)
    end function guard_allows

    subroutine guard_forgive(guard, key)
        !! The last attempt was right and does not count.
        type(guard_t), intent(inout) :: guard
        character(len=*), intent(in) :: key
        integer :: k

        call lock_take(guard%lock)
        k = bucket(guard, key)
        guard%level(k) = max(0.0, guard%level(k) - 1)
        call lock_give(guard%lock)
    end subroutine guard_forgive

    integer function bucket(guard, key)
        type(guard_t), intent(inout) :: guard
        character(len=*), intent(in) :: key
        character(len=:), allocatable :: secret
        type(status_t) :: ignored
        integer(int64) :: hash

        if (guard%secret == '') then
            call random_name(secret, ignored)
            guard%secret = secret
        end if
        hash = fnv1a_string(guard%secret//key)
        bucket = int(iand(ieor(hash, shiftr(hash, 31)), int(BUCKETS - 1, int64)))
    end function bucket

end module dat_guard
