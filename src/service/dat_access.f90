module dat_access
    !! Sessions of people, who have a name and a password, and keys of
    !! programs. Both are told by a token that only their owner has.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_NOT_FOUND
    use dat_accounts_state
    use dat_names, only: name_add, name_find, name_remove
    use dat_secrets, only: password_is_right, random_token, TOKEN_LENGTH
    implicit none
    private

    public :: session_begin, session_end, session_who, key_make, key_remove, key_who

    integer, parameter, public :: ID_LENGTH = 16
    integer, parameter :: SESSIONS_OF_USER = 50

    type, public :: who_t
        !! Who asks. Nobody has an empty name and no roles.
        character(len=:), allocatable :: name, roles
    contains
        procedure :: has => who_has
    end type who_t

contains

    pure logical function who_has(self, role)
        class(who_t), intent(in) :: self
        character(len=*), intent(in) :: role

        who_has = .false.
        if (allocated(self%roles)) who_has = has_role(self%roles, role)
    end function who_has

    ! sessions

    subroutine session_begin(accounts, name, password, token, status)
        !! STD_ERR_DENIED if name and password do not fit, without saying which
        !! of them is wrong.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, password
        character(len=TOKEN_LENGTH), intent(out) :: token
        type(status_t), intent(out) :: status
        type(status_t) :: kept
        character(len=:), allocatable :: hash
        integer :: user, place
        logical :: is_right

        token = ''
        call hash_of(accounts, name, hash)
        call password_is_right(password, hash, is_right, status)
        if (.not. status%ok()) return
        if (is_right) call random_token(token, status)
        if (.not. status%ok()) return
        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        if (is_right .and. user > 0) then
            ! somebody may have changed it meanwhile
            is_right = accounts%users(user)%hash == hash .and. .not. accounts%users(user)%is_disabled
        end if
        if (is_right .and. user > 0) then
            call end_oldest(accounts, user)
            call name_add(accounts%session_names, sha256_string(token), place)
            call make_room(accounts)
            accounts%sessions(place) = session_t(user, seconds_now(accounts), seconds_now(accounts))
            accounts%sessions_changed = .true.
        else
            token = ''
            status = status_fail(STD_ERR_DENIED, 'name or password is wrong')
        end if
        call lock_give(accounts%lock)
        ! without a place on the disk people can still log in, `accounts_keep` tells it
        if (status%ok()) call save_sessions(accounts, kept)
    end subroutine session_begin

    subroutine end_oldest(accounts, user)
        !! If the user has as many as are allowed.
        type(accounts_t), intent(inout) :: accounts
        integer, intent(in) :: user
        integer :: k, n, oldest

        n = 0
        oldest = 0
        do k = 1, accounts%session_names%n
            if (.not. allocated(accounts%session_names%names(k)%s)) cycle
            if (accounts%sessions(k)%user /= user) cycle
            n = n + 1
            if (oldest > 0) then
                if (accounts%sessions(oldest)%seen <= accounts%sessions(k)%seen) cycle
            end if
            oldest = k
        end do
        if (n >= SESSIONS_OF_USER) call name_remove(accounts%session_names, oldest)
    end subroutine end_oldest

    subroutine session_end(accounts, token)
        !! Also on the disk, so that a crash does not bring it back.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: token
        type(status_t) :: kept
        integer :: place

        call lock_take(accounts%lock)
        place = name_find(accounts%session_names, sha256_string(token))
        if (place > 0) then
            call name_remove(accounts%session_names, place)
            accounts%sessions_changed = .true.
        end if
        call lock_give(accounts%lock)
        if (place > 0) call save_sessions(accounts, kept)
    end subroutine session_end

    subroutine session_who(accounts, token, who)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: token
        type(who_t), intent(out) :: who
        integer(int64) :: now
        integer :: place

        who%name = ''
        who%roles = ' '
        if (len(token) /= TOKEN_LENGTH) return
        now = seconds_now(accounts)
        call lock_take(accounts%lock)
        place = name_find(accounts%session_names, sha256_string(token))
        if (place > 0) then
            if (is_running(accounts, place, now)) then
                associate (session => accounts%sessions(place))
                    who%name = accounts%user_names%names(session%user)%s
                    who%roles = accounts%users(session%user)%roles
                    ! not with each request, since it is written to the disk
                    if (now - session%seen > 3600) then
                        session%seen = now
                        accounts%sessions_changed = .true.
                    end if
                end associate
            end if
        end if
        call lock_give(accounts%lock)
    end subroutine session_who

    ! keys of programs

    subroutine key_make(accounts, name, label, roles, token, status)
        !! A key can only do what its user may do, also after a change.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, label, roles
        character(len=TOKEN_LENGTH), intent(out) :: token
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: normal
        integer :: user, place
        logical :: is_right

        token = ''
        call roles_normal(roles, normal, is_right)
        is_right = is_right .and. len(label) <= 200 .and. scan(label, achar(9)//achar(10)//achar(13)//achar(0)) == 0
        if (.not. is_right) status = status_fail(STD_ERR_ARGUMENT, 'wrong roles or label')
        if (is_right) call random_token(token, status)
        if (.not. status%ok()) return
        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        if (user > 0) then
            call name_add(accounts%key_names, sha256_string(token), place)
            call make_room(accounts)
            accounts%keys(place) = key_t(user, normal, label, seconds_now(accounts), 0_int64)
        else
            status = status_fail(STD_ERR_NOT_FOUND, 'no such user')
        end if
        call lock_give(accounts%lock)
        if (status%ok()) call save_people(accounts, status)
    end subroutine key_make

    subroutine key_remove(accounts, name, id, status)
        !! `id` is how the list of keys calls it.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, id
        type(status_t), intent(out) :: status
        integer :: k, user

        status = status_fail(STD_ERR_NOT_FOUND, 'no such key')
        if (len(id) /= ID_LENGTH) return
        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        do k = 1, accounts%key_names%n
            if (.not. allocated(accounts%key_names%names(k)%s)) cycle
            if (accounts%keys(k)%user /= user .or. accounts%key_names%names(k)%s(:ID_LENGTH) /= id) cycle
            call name_remove(accounts%key_names, k)
            status = status_t()
            exit
        end do
        call lock_give(accounts%lock)
        if (status%ok()) call save_people(accounts, status)
    end subroutine key_remove

    subroutine key_who(accounts, token, who)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: token
        type(who_t), intent(out) :: who
        integer(int64) :: now
        integer :: place

        who%name = ''
        who%roles = ' '
        if (len(token) /= TOKEN_LENGTH) return
        now = seconds_now(accounts)
        call lock_take(accounts%lock)
        place = name_find(accounts%key_names, sha256_string(token))
        if (place > 0) then
            associate (key => accounts%keys(place), user => accounts%users(accounts%keys(place)%user))
                if (.not. user%is_disabled) then
                    who%name = accounts%user_names%names(key%user)%s
                    call roles_within(key%roles, user%roles, who%roles)
                    if (now - key%seen > 86400) then
                        key%seen = now
                        accounts%people_changed = .true.
                    end if
                end if
            end associate
        end if
        call lock_give(accounts%lock)
    end subroutine key_who

end module dat_access
