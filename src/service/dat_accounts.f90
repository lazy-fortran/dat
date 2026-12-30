module dat_accounts
    !! Who may use a service, and with which roles. A role is a word that the
    !! program gives a meaning. `admin` manages the accounts themselves.
    !!
    !! With an error, a change that could not be written holds until the
    !! program ends, and `accounts_keep` tries again to write it.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_EXISTS, STD_ERR_NOT_FOUND
    use dat_accounts_state
    use dat_names, only: name_add, name_find, name_remove
    use dat_secrets, only: password_hash, password_is_right, random_token, LONGEST_PASSWORD, TOKEN_LENGTH
    use dat_vault, only: vault_t
    implicit none
    private

    public :: accounts_open, accounts_keep, accounts_empty, accounts_t
    public :: account_invite, account_accept, account_set_password, account_set_roles, account_set_disabled, account_remove

    integer, parameter, public :: SHORTEST_PASSWORD = 10
    character(len=*), parameter :: ADMIN = 'admin'

contains

    subroutine accounts_open(accounts, vault, status)
        type(accounts_t), intent(inout) :: accounts
        class(vault_t), intent(in), target :: vault
        type(status_t), intent(out) :: status

        accounts%vault => vault
        call accounts_load(accounts, status)
    end subroutine accounts_open

    logical function accounts_empty(accounts)
        !! Nobody can log in, so the program should invite the first one.
        type(accounts_t), intent(inout) :: accounts

        call lock_take(accounts%lock)
        accounts_empty = accounts%user_names%count == 0
        call lock_give(accounts%lock)
    end function accounts_empty

    subroutine accounts_keep(accounts, status, sessions_too)
        !! Called from time to time: forgets what has ended and writes what
        !! has changed.
        type(accounts_t), intent(inout) :: accounts
        type(status_t), intent(out) :: status
        logical, intent(in) :: sessions_too
        integer(int64) :: now
        integer :: k
        logical :: people, sessions

        now = seconds_now(accounts)
        call lock_take(accounts%lock)
        do k = 1, accounts%session_names%n
            if (.not. allocated(accounts%session_names%names(k)%s)) cycle
            if (is_running(accounts, k, now)) cycle
            call name_remove(accounts%session_names, k)
            accounts%sessions_changed = .true.
        end do
        do k = 1, accounts%invitation_names%n
            if (.not. allocated(accounts%invitation_names%names(k)%s)) cycle
            if (accounts%invitations(k)%expires > now) cycle
            call name_remove(accounts%invitation_names, k)
            accounts%people_changed = .true.
        end do
        people = accounts%people_changed
        sessions = accounts%sessions_changed .and. sessions_too
        call lock_give(accounts%lock)
        if (people) call save_people(accounts, status)
        if (sessions .and. status%ok()) call save_sessions(accounts, status)
    end subroutine accounts_keep

    subroutine save_both(accounts, status)
        !! The sessions first: after a crash between the two, those that a
        !! change ended have to be gone, or a thief would keep his.
        type(accounts_t), intent(inout) :: accounts
        type(status_t), intent(out) :: status

        call save_sessions(accounts, status)
        if (status%ok()) call save_people(accounts, status)
    end subroutine save_both

    ! users

    subroutine account_invite(accounts, roles, seconds, token, status, user)
        !! Whoever has the token chooses a name and a password. With `user` it
        !! is for this user, who only chooses a new password.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: roles
        integer(int64), intent(in) :: seconds
        character(len=TOKEN_LENGTH), intent(out) :: token
        type(status_t), intent(out) :: status
        character(len=*), intent(in), optional :: user
        character(len=:), allocatable :: normal
        integer :: place
        logical :: is_right

        call roles_normal(roles, normal, is_right)
        if (.not. is_right) status = status_fail(STD_ERR_ARGUMENT, 'a role has small letters, digits and hyphens')
        if (is_right) call random_token(token, status)
        if (.not. status%ok()) return
        call lock_take(accounts%lock)
        if (present(user)) then
            if (name_find(accounts%user_names, user) == 0) status = status_fail(STD_ERR_NOT_FOUND, 'no such user')
        end if
        if (status%ok()) then
            call name_add(accounts%invitation_names, sha256_string(token), place)
            call make_room(accounts)
            accounts%invitations(place)%roles = normal
            accounts%invitations(place)%user = ''
            if (present(user)) accounts%invitations(place)%user = user
            accounts%invitations(place)%expires = seconds_now(accounts) + seconds
        end if
        call lock_give(accounts%lock)
        if (status%ok()) call save_people(accounts, status)
    end subroutine account_invite

    subroutine account_accept(accounts, token, name, password, status)
        !! An invitation is good for one user.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: token, name, password
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: hash
        character(len=64) :: digest
        integer :: place, user

        digest = sha256_string(token)
        call check_password(password, status)
        if (status%ok()) call look()
        if (.not. status%ok()) return
        call password_hash(password, hash, status)
        if (.not. status%ok()) return
        call lock_take(accounts%lock)
        call look_with_lock()
        if (status%ok()) then
            associate (invitation => accounts%invitations(place))
                if (len(invitation%user) > 0) then
                    user = name_find(accounts%user_names, invitation%user)
                    accounts%users(user)%hash = hash
                    call end_sessions(accounts, user, '')
                else
                    call name_add(accounts%user_names, name, user)
                    call make_room(accounts)
                    accounts%users(user) = user_t(hash, invitation%roles, .false., seconds_now(accounts))
                end if
            end associate
            call name_remove(accounts%invitation_names, place)
        end if
        call lock_give(accounts%lock)
        if (status%ok()) call save_both(accounts, status)

    contains

        subroutine look()
            call lock_take(accounts%lock)
            call look_with_lock()
            call lock_give(accounts%lock)
        end subroutine look

        subroutine look_with_lock()
            place = name_find(accounts%invitation_names, digest)
            if (place > 0) then
                if (accounts%invitations(place)%expires <= seconds_now(accounts)) place = 0
            end if
            if (place == 0) then
                status = status_fail(STD_ERR_DENIED, 'no such invitation')
            else if (len(accounts%invitations(place)%user) > 0) then
                if (name_find(accounts%user_names, accounts%invitations(place)%user) == 0) &
                    status = status_fail(STD_ERR_NOT_FOUND, 'no such user')
            else if (.not. is_name(name)) then
                status = status_fail(STD_ERR_ARGUMENT, 'a name has 1 to 64 small letters, digits and .-_@')
            else if (name_find(accounts%user_names, name) > 0) then
                status = status_fail(STD_ERR_EXISTS, 'the name is taken')
            end if
        end subroutine look_with_lock
    end subroutine account_accept

    pure logical function is_name(name)
        character(len=*), intent(in) :: name

        is_name = len(name) >= 1 .and. len(name) <= 64 .and. &
            verify(name, 'abcdefghijklmnopqrstuvwxyz0123456789.-_@') == 0
    end function is_name

    subroutine check_password(password, status)
        character(len=*), intent(in) :: password
        type(status_t), intent(out) :: status

        if (len(password) < SHORTEST_PASSWORD .or. len(password) > LONGEST_PASSWORD) &
            status = status_fail(STD_ERR_ARGUMENT, 'a password has 10 to 256 characters')
    end subroutine check_password

    subroutine account_set_password(accounts, name, old, new, session, status)
        !! Ends all sessions of the user but this one.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, old, new, session
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: hash, present_hash
        logical :: is_right
        integer :: user

        call check_password(new, status)
        if (.not. status%ok()) return
        call hash_of(accounts, name, present_hash)
        call password_is_right(old, present_hash, is_right, status)
        if (status%ok() .and. .not. is_right) status = status_fail(STD_ERR_DENIED, 'the old password is wrong')
        if (status%ok()) call password_hash(new, hash, status)
        if (.not. status%ok()) return
        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        if (user > 0) then
            accounts%users(user)%hash = hash
            call end_sessions(accounts, user, session)
        end if
        call lock_give(accounts%lock)
        call save_both(accounts, status)
    end subroutine account_set_password

    subroutine account_set_roles(accounts, name, roles, status)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, roles
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: normal
        logical :: is_right
        integer :: user

        call roles_normal(roles, normal, is_right)
        if (.not. is_right) then
            status = status_fail(STD_ERR_ARGUMENT, 'a role has small letters, digits and hyphens')
            return
        end if
        call lock_take(accounts%lock)
        call find_user(accounts, name, user, status, keeps_admin=has_role(normal, ADMIN))
        if (status%ok()) accounts%users(user)%roles = normal
        call lock_give(accounts%lock)
        if (status%ok()) call save_people(accounts, status)
    end subroutine account_set_roles

    subroutine account_set_disabled(accounts, name, is_disabled, status)
        !! Sessions end at once, and the keys do not work until it is undone.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name
        logical, intent(in) :: is_disabled
        type(status_t), intent(out) :: status
        integer :: user

        call lock_take(accounts%lock)
        call find_user(accounts, name, user, status, keeps_admin=.not. is_disabled)
        if (status%ok()) then
            accounts%users(user)%is_disabled = is_disabled
            if (is_disabled) call end_sessions(accounts, user, '')
        end if
        call lock_give(accounts%lock)
        if (status%ok()) call save_both(accounts, status)
    end subroutine account_set_disabled

    subroutine account_remove(accounts, name, status)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name
        type(status_t), intent(out) :: status
        integer :: user, k

        call lock_take(accounts%lock)
        call find_user(accounts, name, user, status, keeps_admin=.false.)
        if (status%ok()) then
            call end_sessions(accounts, user, '')
            do k = 1, accounts%key_names%n
                if (.not. allocated(accounts%key_names%names(k)%s)) cycle
                if (accounts%keys(k)%user == user) call name_remove(accounts%key_names, k)
            end do
            do k = 1, accounts%invitation_names%n
                if (.not. allocated(accounts%invitation_names%names(k)%s)) cycle
                if (accounts%invitations(k)%user == name) call name_remove(accounts%invitation_names, k)
            end do
            call name_remove(accounts%user_names, user)
        end if
        call lock_give(accounts%lock)
        if (status%ok()) call save_both(accounts, status)
    end subroutine account_remove

    subroutine find_user(accounts, name, user, status, keeps_admin)
        !! Refuses to take the last administrator away.
        type(accounts_t), intent(in) :: accounts
        character(len=*), intent(in) :: name
        integer, intent(out) :: user
        type(status_t), intent(out) :: status
        logical, intent(in) :: keeps_admin
        integer :: k

        user = name_find(accounts%user_names, name)
        if (user == 0) then
            status = status_fail(STD_ERR_NOT_FOUND, 'no such user')
            return
        end if
        if (keeps_admin .or. .not. is_admin(user)) return
        do k = 1, accounts%user_names%n
            if (k == user .or. .not. allocated(accounts%user_names%names(k)%s)) cycle
            if (is_admin(k)) return
        end do
        status = status_fail(STD_ERR_DENIED, 'this is the last administrator')

    contains

        logical function is_admin(place)
            integer, intent(in) :: place

            is_admin = has_role(accounts%users(place)%roles, ADMIN) .and. .not. accounts%users(place)%is_disabled
        end function is_admin
    end subroutine find_user

end module dat_accounts
