module account_cases
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: background_start, background_t, background_wait
    use fortstd_status, only: status_t, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_EXISTS, STD_ERR_FORMAT, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_exists, file_read_all, file_remove, file_write_all, folder_create_temporary, &
        folder_remove_tree
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use dat_access
    use dat_accounts
    use dat_names
    use dat_sealed_vault
    use dat_secrets
    use dat_vault
    implicit none

    character(len=*), parameter :: GOOD = 'correct horse battery'
    type(test_suite_t) :: suite
    type(status_t) :: status

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what

        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine passwords()
        !! The hash was made by the Argon2id of another program (OpenSSL
        !! through Python's cryptography).
        character(len=*), parameter :: KNOWN = '$argon2id$v=19$m=19456,t=2,p=1$MDEyMzQ1Njc4OWFiY2RlZg$'// &
            '69I7qCjDTsQwhQqFvpQJiqEI0lGQvxC84fXE0Ktxca4'
        character(len=:), allocatable :: hash, other
        logical :: is_right

        call password_is_right(GOOD, KNOWN, is_right, status)
        call check(is_right .and. status%ok(), 'hash of another program')
        call password_is_right(GOOD//' ', KNOWN, is_right, status)
        call check(.not. is_right, 'a blank more')
        call password_is_right(GOOD, '', is_right, status)
        call check(.not. is_right .and. status%ok(), 'nobody')
        call password_hash(GOOD, hash, status)
        call password_hash(GOOD, other, status)
        call password_is_right(GOOD, hash, is_right, status)
        call check(is_right .and. hash /= other .and. len(hash) == len(KNOWN), 'own hash with a salt')
        call password_cost(64, 1)
        call password_hash(GOOD, hash, status)
        call check(index(hash, '$argon2id$v=19$m=64,t=1,p=1$') == 1, 'another cost')
        call password_is_right(GOOD, hash, is_right, status)
        call check(is_right, 'and right with it')
        call password_is_right(GOOD, KNOWN, is_right, status)
        call check(is_right, 'old hashes keep theirs')
        call password_is_right(GOOD, hash(:len(hash) - 1), is_right, status)
        call check(.not. is_right .and. status%ok(), 'a hash that is cut')
    end subroutine passwords

    subroutine names_in_chains()
        type(names_t) :: names
        character(len=12) :: name
        integer :: k, place, places(5000)
        logical :: is_right

        do k = 1, 5000
            write (name, '(a, i0)') 'n', k
            call name_add(names, trim(name), places(k))
        end do
        do k = 1, 5000, 3
            call name_remove(names, places(k))
        end do
        is_right = names%count == 3333
        do k = 1, 5000
            write (name, '(a, i0)') 'n', k
            place = name_find(names, trim(name))
            if (modulo(k, 3) == 1) then
                is_right = is_right .and. place == 0
            else
                is_right = is_right .and. place == places(k)
            end if
        end do
        call check(is_right, 'names stay at their places')
        call name_add(names, 'new', place)
        call check(place <= 5000 .and. names%n == 5000, 'free places are used again')
    end subroutine names_in_chains

    subroutine first_user(accounts)
        type(accounts_t), intent(inout) :: accounts
        character(len=TOKEN_LENGTH) :: token, session
        type(who_t) :: who

        call check(accounts_empty(accounts), 'nobody at first')
        call account_invite(accounts, 'admin  reader', 3600_int64, token, status)
        call account_accept(accounts, token, 'Ann', GOOD, status)
        call check(status%code == STD_ERR_ARGUMENT, 'capital letters')
        call account_accept(accounts, token, 'ann', 'short', status)
        call check(status%code == STD_ERR_ARGUMENT, 'a short password')
        call account_accept(accounts, token, 'ann', GOOD, status)
        call check(status%ok() .and. .not. accounts_empty(accounts), 'an invitation accepted')
        call account_accept(accounts, token, 'bob', GOOD, status)
        call check(status%code == STD_ERR_DENIED, 'but only once')
        call session_begin(accounts, 'ann', GOOD//'x', session, status)
        call check(status%code == STD_ERR_DENIED .and. session == '', 'wrong password')
        call session_begin(accounts, 'eve', GOOD, session, status)
        call check(status%code == STD_ERR_DENIED, 'unknown name')
        call session_begin(accounts, 'ann', GOOD, session, status)
        call session_who(accounts, session, who)
        call check(who%name == 'ann' .and. who%has('admin') .and. who%has('reader') .and. .not. who%has('read') &
            .and. .not. who%has('admin reader') .and. .not. who%has(''), 'a session with its roles')
        call session_who(accounts, repeat('0', TOKEN_LENGTH), who)
        call check(who%name == '' .and. .not. who%has('admin'), 'a token that nobody has')
        call session_end(accounts, session)
        call session_who(accounts, session, who)
        call check(who%name == '', 'a session that has ended')
    end subroutine first_user

    subroutine second_user(accounts)
        type(accounts_t), intent(inout) :: accounts
        character(len=TOKEN_LENGTH) :: token, here, there, key
        type(who_t) :: who

        call account_invite(accounts, 'reader writer', 3600_int64, token, status)
        call account_accept(accounts, token, 'ann', GOOD, status)
        call check(status%code == STD_ERR_EXISTS, 'a name that is taken')
        call account_accept(accounts, token, 'bob', GOOD, status)
        call session_begin(accounts, 'bob', GOOD, here, status)
        call session_begin(accounts, 'bob', GOOD, there, status)
        call account_set_password(accounts, 'bob', 'wrong password', 'another password', here, status)
        call check(status%code == STD_ERR_DENIED, 'the old password is asked for')
        call account_set_password(accounts, 'bob', GOOD, 'another password', here, status)
        call session_who(accounts, here, who)
        call check(who%name == 'bob', 'this session goes on')
        call session_who(accounts, there, who)
        call check(who%name == '', 'the others end with the old password')
        call session_begin(accounts, 'bob', GOOD, there, status)
        call check(.not. status%ok(), 'which is no longer good')
        call key_make(accounts, 'bob', 'crawler at home', 'writer admin', key, status)
        call key_who(accounts, key, who)
        call check(who%name == 'bob' .and. who%has('writer') .and. .not. who%has('admin') .and. &
            .not. who%has('reader'), 'a key has no more than its user')
        call account_set_roles(accounts, 'bob', 'reader', status)
        call key_who(accounts, key, who)
        call check(who%name == 'bob' .and. .not. who%has('writer'), 'also after a change')
        call account_set_roles(accounts, 'ann', 'reader', status)
        call check(status%code == STD_ERR_DENIED, 'the last administrator stays')
        call account_set_disabled(accounts, 'bob', .true., status)
        call session_who(accounts, here, who)
        call check(who%name == '', 'disabled at once')
        call key_who(accounts, key, who)
        call check(who%name == '', 'with all keys')
        call session_begin(accounts, 'bob', 'another password', here, status)
        call check(.not. status%ok(), 'and without a login')
        call account_set_disabled(accounts, 'bob', .false., status)
        call account_invite(accounts, '', 3600_int64, token, status, user='bob')
        call account_accept(accounts, token, '', 'a third password', status)
        call session_begin(accounts, 'bob', 'a third password', here, status)
        call check(status%ok(), 'a new password by invitation')
    end subroutine second_user

    subroutine time_goes_by(accounts)
        type(accounts_t), intent(inout) :: accounts
        character(len=TOKEN_LENGTH) :: token, session
        type(who_t) :: who

        call session_begin(accounts, 'ann', GOOD, session, status)
        call account_invite(accounts, 'reader', 100_int64, token, status)
        accounts%time_ahead = 101
        call account_accept(accounts, token, 'carl', GOOD, status)
        call check(status%code == STD_ERR_DENIED, 'an invitation ends')
        accounts%time_ahead = 29*86400
        call session_who(accounts, session, who)
        call check(who%name == 'ann', 'a session that is used lasts')
        accounts%time_ahead = 58*86400
        call session_who(accounts, session, who)
        call check(who%name == 'ann', 'and goes on lasting')
        accounts%time_ahead = 89*86400
        call session_who(accounts, session, who)
        call check(who%name == '', 'until it rests for a month')
        call accounts_keep(accounts, status, .true.)
        call check(accounts%invitation_names%count == 0 .and. accounts%session_names%count == 0, 'nothing old is kept')
        accounts%time_ahead = 0
    end subroutine time_goes_by

    subroutine after_a_start(vault)
        class(vault_t), intent(in), target :: vault
        type(accounts_t) :: before, after, third
        character(len=TOKEN_LENGTH) :: session, key
        type(who_t) :: who

        call accounts_open(before, vault, status)
        call session_begin(before, 'ann', GOOD, session, status)
        call key_make(before, 'ann', 'a label with blanks', 'reader', key, status)
        ! as after a crash: nothing is tidied up before
        call accounts_open(after, vault, status)
        call check(status%ok(), 'loaded again')
        call session_who(after, session, who)
        call check(who%name == 'ann' .and. who%has('admin'), 'sessions are there after a start')
        call key_who(after, key, who)
        call check(who%name == 'ann' .and. who%has('reader'), 'and keys')
        call session_begin(after, 'ann', GOOD, session, status)
        call check(status%ok(), 'and passwords')
        call accounts_keep(after, status, .true.)
        call session_end(after, session)
        call accounts_open(third, vault, status)
        call session_who(third, session, who)
        call check(who%name == '', 'a logout holds after a crash')
        call account_remove(after, 'bob', status)
        call session_begin(after, 'bob', 'a third password', session, status)
        call check(.not. status%ok(), 'but nobody who was removed')
    end subroutine after_a_start

    subroutine sealed_files()
        type(sealed_vault_t), target :: vault, other
        character(len=:), allocatable :: folder, text, bytes
        logical :: is_there

        call folder_create_temporary('dat-accounts-', folder, status)
        call sealed_vault_open(vault, folder//'/vault', folder//'/key', status)
        call check(status%ok(), 'a new vault')
        call file_write_all(folder//'/vault/accounts.sealed.tmp-0123', 'half of', status)
        call sealed_vault_open(vault, folder//'/vault', folder//'/key', status)
        call check(status%ok() .and. .not. file_exists(folder//'/vault/accounts.sealed.tmp-0123'), 'halves are removed')
        call vault%read('nothing', text, is_there, status)
        call check(status%ok() .and. .not. is_there, 'nothing there yet')
        call vault%write('one', 'some secret text', status)
        call vault%write('two', '', status)
        call sealed_vault_open(other, folder//'/vault', folder//'/key', status)
        call other%read('one', text, is_there, status)
        call check(is_there .and. text == 'some secret text', 'read again')
        call other%read('two', text, is_there, status)
        call check(status%ok() .and. is_there .and. len(text) == 0, 'an empty text')
        call file_read_all(folder//'/vault/one.sealed', bytes, status)
        call check(index(bytes, 'secret') == 0, 'nothing can be read on the disk')
        call file_write_all(folder//'/vault/two.sealed', bytes, status)
        call vault%read('two', text, is_there, status)
        call check(status%code == STD_ERR_FORMAT, 'files that were exchanged')
        bytes(40:40) = achar(ieor(iachar(bytes(40:40)), 1))
        call file_write_all(folder//'/vault/one.sealed', bytes, status)
        call vault%read('one', text, is_there, status)
        call check(status%code == STD_ERR_FORMAT, 'one bit changed')
        call vault%write('../x', 'y', status)
        call check(status%code == STD_ERR_ARGUMENT, 'no way out of the folder')
        call file_remove(folder//'/key', status)
        call sealed_vault_open(other, folder//'/vault', folder//'/key', status)
        call check(status%code == STD_ERR_NOT_FOUND, 'a lost key is not replaced')
        call folder_remove_tree(folder//'/vault', status)
        call sealed_vault_open(vault, folder//'/vault', folder//'/key', status)
        call all_of_it(vault)
        call folder_remove_tree(folder, status)
    end subroutine sealed_files

    subroutine all_of_it(vault)
        class(vault_t), intent(in), target :: vault
        type(accounts_t) :: accounts

        call accounts_open(accounts, vault, status)
        call first_user(accounts)
        call second_user(accounts)
        call time_goes_by(accounts)
        call after_a_start(vault)
    end subroutine all_of_it

    subroutine damaged_texts()
        type(memory_vault_t), target :: vault
        type(accounts_t) :: first, second, third

        call vault%write('accounts', 'dat accounts 1'//achar(10)//'user'//achar(9)//'ann', status)
        call accounts_open(first, vault, status)
        call check(status%code == STD_ERR_FORMAT, 'a line that breaks off')
        call vault%write('accounts', '', status)
        call accounts_open(second, vault, status)
        call check(status%code == STD_ERR_FORMAT, 'no first line')
        call vault%write('accounts', 'dat accounts 1'//achar(10)//'key'//repeat(achar(9)//'1', 6)//achar(10), status)
        call accounts_open(third, vault, status)
        call check(status%code == STD_ERR_FORMAT, 'a key of nobody')
    end subroutine damaged_texts

    subroutine disk_full()
        type(memory_vault_t), target :: vault
        type(accounts_t) :: accounts
        character(len=TOKEN_LENGTH) :: token

        call accounts_open(accounts, vault, status)
        vault%is_failing = .true.
        call account_invite(accounts, 'reader', 100_int64, token, status)
        call check(.not. status%ok(), 'a change that cannot be written is told')
        vault%is_failing = .false.
        call accounts_keep(accounts, status, .true.)
        call check(status%ok() .and. .not. accounts%people_changed, 'and written later')
    end subroutine disk_full

    ! many at once

    subroutine from_threads()
        type(memory_vault_t), target :: vault
        type(accounts_t), target :: accounts
        type(background_t) :: threads(8)
        character(len=TOKEN_LENGTH) :: token
        integer :: k

        call accounts_open(accounts, vault, status)
        call account_invite(accounts, 'admin', 100_int64, token, status)
        call account_accept(accounts, token, 'ann', GOOD, status)
        do k = 1, size(threads)
            call background_start(threads(k), come_and_go, c_loc(accounts), status)
        end do
        do k = 1, size(threads)
            call background_wait(threads(k))
        end do
        call check(accounts%key_names%count == 0 .and. accounts%session_names%count == 0, 'eight threads')
    end subroutine from_threads

    recursive subroutine come_and_go(context)
        type(c_ptr), intent(in) :: context
        type(accounts_t), pointer :: accounts
        character(len=TOKEN_LENGTH) :: token, key
        type(who_t) :: who
        type(status_t) :: own
        integer :: k

        call c_f_pointer(context, accounts)
        call session_begin(accounts, 'ann', GOOD, token, own)
        do k = 1, 200
            call key_make(accounts, 'ann', 'x', 'admin', key, own)
            call key_who(accounts, key, who)
            if (who%name /= 'ann') error stop 'a key is lost'
            call key_remove(accounts, 'ann', digest_id(key), own)
            if (.not. own%ok()) error stop 'a key cannot be removed'
            call session_who(accounts, token, who)
            if (.not. who%has('admin')) error stop 'a session is lost'
        end do
        call session_end(accounts, token)
    end subroutine come_and_go

    function digest_id(token) result(id)
        use fortstd_hash, only: sha256_string
        character(len=*), intent(in) :: token
        character(len=ID_LENGTH) :: id
        character(len=64) :: digest

        digest = sha256_string(token)
        id = digest(:ID_LENGTH)
    end function digest_id

end module account_cases

program test_accounts
    use account_cases

    call test_suite_init(suite, 'accounts')
    call passwords()
    call names_in_chains()
    call sealed_files()
    call damaged_texts()
    call disk_full()
    call from_threads()
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_accounts
