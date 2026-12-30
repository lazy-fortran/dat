module dat_claims
    !! A claim on a name for some seconds, for example of a crawler on a site.
    !! Each has a number that is larger than all before it, also after a new
    !! start of the program. Whoever writes something for the owner of a claim
    !! first asks `claim_holds`, so that nobody who comes too late can write.
    !!
    !! Claims themselves are not stored. After a new start none is given for
    !! the time that one can last, so no name has two owners.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_FORMAT
    use fortstd_system, only: time_steady
    use dat_names, only: name_add, name_find, name_remove, names_t
    use dat_vault, only: vault_t
    implicit none
    private

    public :: claims_open, claims_keep, claims_held, claim_take, claim_extend, claim_end, claim_holds

    character(len=*), parameter :: TEXT_NAME = 'claims'
    integer(int64), parameter :: SECOND = 1000000000, RESERVED = 1048576

    type, public :: claims_t
        private
        class(vault_t), pointer :: vault => null()
        type(lock_t) :: lock
        type(names_t) :: names
        integer(int64), allocatable :: numbers(:), ends(:)
        integer(int64) :: last = 0                  ! number given
        integer(int64) :: limit = 0                 ! the vault knows that numbers up to here may be given
        integer(int64) :: not_before = 0
        integer(int64) :: longest = 60*SECOND
    end type claims_t

contains

    subroutine claims_open(claims, vault, status, longest)
        !! `longest` seconds is the most that a claim lasts.
        type(claims_t), intent(inout) :: claims
        class(vault_t), intent(in), target :: vault
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: longest
        character(len=:), allocatable :: text
        logical :: is_there
        integer :: code

        claims%vault => vault
        if (present(longest)) claims%longest = longest*SECOND
        allocate (claims%numbers(64), claims%ends(64))
        call claims%vault%read(TEXT_NAME, text, is_there, status)
        if (.not. status%ok() .or. .not. is_there) return
        read (text, *, iostat=code) claims%limit
        if (code /= 0 .or. claims%limit < 0) then
            status = status_fail(STD_ERR_FORMAT, 'the last number of the claims cannot be read')
            return
        end if
        claims%last = claims%limit
        claims%not_before = time_steady() + claims%longest
    end subroutine claims_open

    subroutine claim_take(claims, name, seconds, number, wait, status)
        !! `number` is 0 if somebody has the name, for `wait` more nanoseconds
        !! at most.
        type(claims_t), intent(inout) :: claims
        character(len=*), intent(in) :: name
        integer, intent(in) :: seconds
        integer(int64), intent(out) :: number, wait
        type(status_t), intent(out) :: status
        integer(int64) :: now
        integer :: place

        number = 0
        now = time_steady()
        call lock_take(claims%lock)
        wait = claims%not_before - now
        place = name_find(claims%names, name)
        if (place > 0) wait = max(wait, claims%ends(place) - now)
        if (wait <= 0) then
            wait = 0
            if (claims%last >= claims%limit) call reserve(claims, status)
            if (status%ok()) then
                call name_add(claims%names, name, place)
                call make_room(claims)
                claims%last = claims%last + 1
                number = claims%last
                claims%numbers(place) = number
                claims%ends(place) = now + min(seconds*SECOND, claims%longest)
            end if
        end if
        call lock_give(claims%lock)
    end subroutine claim_take

    subroutine reserve(claims, status)
        !! Many numbers at once, since this waits for the disk.
        type(claims_t), intent(inout) :: claims
        type(status_t), intent(out) :: status
        character(len=20) :: text

        write (text, '(i0)') claims%last + RESERVED
        call claims%vault%write(TEXT_NAME, trim(text), status)
        if (status%ok()) claims%limit = claims%last + RESERVED
    end subroutine reserve

    subroutine make_room(claims)
        type(claims_t), intent(inout) :: claims
        integer(int64), allocatable :: more(:)
        integer :: n

        n = size(claims%ends)
        if (claims%names%n <= n) return
        allocate (more(2*n))
        more(:n) = claims%numbers
        call move_alloc(more, claims%numbers)
        allocate (more(2*n))
        more(:n) = claims%ends
        call move_alloc(more, claims%ends)
    end subroutine make_room

    integer function held_place(claims, name, number) result(place)
        !! 0 if this claim has ended. One whose time is over, but whose name
        !! nobody else has taken, has ended too.
        type(claims_t), intent(in) :: claims
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: number

        place = name_find(claims%names, name)
        if (place == 0) return
        if (claims%numbers(place) /= number .or. claims%ends(place) <= time_steady()) place = 0
    end function held_place

    logical function claim_holds(claims, name, number)
        type(claims_t), intent(inout) :: claims
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: number

        call lock_take(claims%lock)
        claim_holds = held_place(claims, name, number) > 0
        call lock_give(claims%lock)
    end function claim_holds

    subroutine claim_extend(claims, name, number, seconds, is_held)
        !! From now on for `seconds`, if the claim still holds.
        type(claims_t), intent(inout) :: claims
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: number
        integer, intent(in) :: seconds
        logical, intent(out) :: is_held
        integer :: place

        call lock_take(claims%lock)
        place = held_place(claims, name, number)
        is_held = place > 0
        if (is_held) claims%ends(place) = time_steady() + min(seconds*SECOND, claims%longest)
        call lock_give(claims%lock)
    end subroutine claim_extend

    subroutine claim_end(claims, name, number)
        type(claims_t), intent(inout) :: claims
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: number
        integer :: place

        call lock_take(claims%lock)
        place = held_place(claims, name, number)
        if (place > 0) call name_remove(claims%names, place)
        call lock_give(claims%lock)
    end subroutine claim_end

    subroutine claims_keep(claims)
        !! Forgets names whose claims have ended. Called from time to time.
        type(claims_t), intent(inout) :: claims
        integer(int64) :: now
        integer :: k

        now = time_steady()
        call lock_take(claims%lock)
        do k = 1, claims%names%n
            if (.not. allocated(claims%names%names(k)%s)) cycle
            if (claims%ends(k) <= now) call name_remove(claims%names, k)
        end do
        call lock_give(claims%lock)
    end subroutine claims_keep

    integer function claims_held(claims)
        type(claims_t), intent(inout) :: claims

        call lock_take(claims%lock)
        claims_held = claims%names%count
        call lock_give(claims%lock)
    end function claims_held

end module dat_claims
