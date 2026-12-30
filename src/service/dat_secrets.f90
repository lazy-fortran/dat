module dat_secrets
    !! Random tokens, hashes of passwords, and comparisons that take the same
    !! time whatever they find.
    use, intrinsic :: iso_fortran_env, only: int64
    use argon2, only: derive_key
    use fortstd_bytes, only: base64_decode
    use fortstd_parallel, only: bell_ring, bell_t, bell_wait, lock_give, lock_t, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_BUSY
    use fortstd_system, only: random_bytes
    implicit none
    private

    public :: random_token, same_secret, password_hash, password_is_right, password_cost

    integer, parameter, public :: TOKEN_LENGTH = 64         ! 256 bits in hexadecimal digits
    integer, parameter, public :: LONGEST_PASSWORD = 256

    character(len=*), parameter :: SCHEME = '$argon2id$v=19$m='
    integer, parameter :: MOST_KIB = 1048576, MOST_PASSES = 20
    integer, parameter :: AT_ONCE = 4, MOST_WAITING = 32

    type(lock_t), save :: lock
    type(bell_t), save :: bell
    integer, save :: n_working = 0, n_waiting = 0
    ! for new hashes, what OWASP recommends at least for Argon2id
    integer, save :: usual_kib = 19456, usual_passes = 2

contains

    subroutine random_token(token, status)
        character(len=TOKEN_LENGTH), intent(out) :: token
        type(status_t), intent(out) :: status
        character(len=TOKEN_LENGTH/2) :: bytes
        character(len=*), parameter :: DIGITS = '0123456789abcdef'
        integer :: k, b

        token = ''
        call random_bytes(bytes, int(len(bytes), int64), status)
        if (.not. status%ok()) return
        do k = 1, len(bytes)
            b = iachar(bytes(k:k))
            token(2*k - 1:2*k - 1) = DIGITS(b/16 + 1:b/16 + 1)
            token(2*k:2*k) = DIGITS(modulo(b, 16) + 1:modulo(b, 16) + 1)
        end do
    end subroutine random_token

    pure logical function same_secret(a, b)
        character(len=*), intent(in) :: a, b
        integer :: k, differences

        same_secret = len(a) == len(b)
        if (.not. same_secret) return
        differences = 0
        do k = 1, len(a)
            differences = ior(differences, ieor(iachar(a(k:k)), iachar(b(k:k))))
        end do
        same_secret = differences == 0
    end function same_secret

    subroutine password_cost(kib, passes)
        !! Of new hashes. Called before other threads work with passwords. The
        !! hashes there are keep their own cost.
        integer, intent(in) :: kib, passes

        usual_kib = min(MOST_KIB, max(8, kib/4*4))
        usual_passes = min(MOST_PASSES, max(1, passes))
    end subroutine password_cost

    subroutine password_hash(password, hash, status)
        !! As other programs write it, so that it can be moved there and back:
        !! "$argon2id$v=19$m=19456,t=2,p=1$salt$key".
        character(len=*), intent(in) :: password
        character(len=:), allocatable, intent(out) :: hash
        type(status_t), intent(out) :: status
        character(len=16) :: salt
        character(len=32) :: key
        character(len=22) :: salt_text
        character(len=43) :: key_text
        character(len=24) :: cost

        hash = ''
        call random_bytes(salt, 16_int64, status)
        if (status%ok()) call derive(password, salt, usual_kib, usual_passes, key, status)
        if (.not. status%ok()) return
        call base64_text(salt, salt_text)
        call base64_text(key, key_text)
        write (cost, '(i0, ",t=", i0, ",p=1$")') usual_kib, usual_passes
        hash = SCHEME//trim(cost)//salt_text//'$'//key_text
    end subroutine password_hash

    subroutine password_is_right(password, hash, is_right, status)
        !! With an empty hash, for a name that nobody has, it takes as long as
        !! with a real one. STD_ERR_BUSY if too many ask at the same time.
        character(len=*), intent(in) :: password, hash
        logical, intent(out) :: is_right
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: salt
        character(len=32) :: key
        character(len=43) :: key_text
        integer :: kib, passes
        logical :: is_hash

        is_right = .false.
        call read_hash(hash, kib, passes, salt, is_hash)
        call derive(password, salt, kib, passes, key, status)
        if (.not. status%ok() .or. .not. is_hash) return
        call base64_text(key, key_text)
        is_right = same_secret(key_text, hash(len(hash) - 42:))
    end subroutine password_is_right

    subroutine read_hash(hash, kib, passes, salt, is_hash)
        character(len=*), intent(in) :: hash
        integer, intent(out) :: kib, passes
        character(len=:), allocatable, intent(out) :: salt
        logical, intent(out) :: is_hash
        integer :: last, comma, code

        kib = usual_kib
        passes = usual_passes
        salt = repeat(' ', 16)
        is_hash = .false.
        last = len(hash) - 66               ! before the salt
        if (index(hash, SCHEME) /= 1 .or. last < len(SCHEME) + 10) return
        associate (cost => hash(len(SCHEME) + 1:last))
            comma = index(cost, ',t=')
            if (comma < 2 .or. comma > 8 .or. index(cost, ',p=1$') /= len(cost) - 4) return
            if (verify(cost(:comma - 1)//cost(comma + 3:len(cost) - 5), '0123456789') > 0) return
            read (cost(:comma - 1), *, iostat=code) kib
            if (code == 0) read (cost(comma + 3:len(cost) - 5), *, iostat=code) passes
        end associate
        if (code == 0) call base64_decode(hash(last + 1:last + 22)//'==', salt, is_hash)
        is_hash = is_hash .and. len(salt) == 16 .and. kib >= 8 .and. kib <= MOST_KIB .and. modulo(kib, 4) == 0 .and. &
            passes >= 1 .and. passes <= MOST_PASSES
        if (is_hash) return
        kib = usual_kib
        passes = usual_passes
        salt = repeat(' ', 16)
    end subroutine read_hash

    subroutine derive(password, salt, kib, passes, key, status)
        !! Some at a time, since each needs much memory and a core.
        character(len=*), intent(in) :: password, salt
        integer, intent(in) :: kib, passes
        character(len=32), intent(out) :: key
        type(status_t), intent(out) :: status
        integer(int64), allocatable :: memory(:)
        character(len=1) :: password_bytes(LONGEST_PASSWORD), salt_bytes(16), key_bytes(32)
        integer :: k, n

        key = ''
        call lock_take(lock)
        if (n_waiting >= MOST_WAITING) then
            call lock_give(lock)
            status = status_fail(STD_ERR_BUSY, 'too many logins at once')
            return
        end if
        n_waiting = n_waiting + 1
        do while (n_working >= AT_ONCE)
            call bell_wait(bell, lock)
        end do
        n_waiting = n_waiting - 1
        n_working = n_working + 1
        call lock_give(lock)
        n = min(len(password), LONGEST_PASSWORD)
        password_bytes = ' '
        do k = 1, n
            password_bytes(k) = password(k:k)
        end do
        do k = 1, 16
            salt_bytes(k) = salt(k:k)
        end do
        allocate (memory(128*(kib + 3)))
        call derive_key(password_bytes, n, salt_bytes, passes, kib, memory, key_bytes)
        do k = 1, 32
            key(k:k) = key_bytes(k)
        end do
        call lock_take(lock)
        n_working = n_working - 1
        call bell_ring(bell)
        call lock_give(lock)
    end subroutine derive

    pure subroutine base64_text(bytes, text)
        !! Without the signs = at the end.
        character(len=*), intent(in) :: bytes
        character(len=*), intent(out) :: text
        character(len=*), parameter :: SIGNS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
        integer :: k, bit, at, value

        do k = 1, len(text)
            value = 0
            do bit = 6*(k - 1), 6*k - 1
                value = 2*value
                at = bit/8 + 1
                if (at <= len(bytes)) value = value + ibits(iachar(bytes(at:at)), 7 - modulo(bit, 8), 1)
            end do
            text(k:k) = SIGNS(value + 1:value + 1)
        end do
    end subroutine base64_text

end module dat_secrets
