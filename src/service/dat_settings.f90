module dat_settings
    !! Settings of a service from a file with one of them in each line:
    !!
    !!     # comment
    !!     port = 8080
    !!     crawler.threads = 4
    !!
    !! The program asks for each with its usual value. What nobody has asked
    !! for is probably misspelt, and `settings_check` tells it.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_fail, status_t, STD_ERR_FORMAT
    use fortstd_system, only: file_read_all
    implicit none
    private

    public :: settings_read, settings_check, setting_text, setting_number, setting_flag

    type :: setting_t
        character(len=:), allocatable :: name, value
        logical :: is_used = .false.
    end type setting_t

    type, public :: settings_t
        private
        integer :: n = 0
        type(setting_t), allocatable :: list(:)
        character(len=:), allocatable :: trouble    ! of the first wrong value
    end type settings_t

contains

    subroutine settings_read(settings, file, status)
        type(settings_t), intent(out) :: settings
        character(len=*), intent(in) :: file
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: text, words
        character(len=12) :: number
        integer :: first, last, line, equals

        call file_read_all(file, text, status)
        if (.not. status%ok()) return
        allocate (settings%list(16))
        first = 1
        line = 0
        do while (first <= len(text))
            last = first + scan(text(first:)//achar(10), achar(10)) - 2
            line = line + 1
            words = trim(adjustl(visible(text(first:last))))
            first = last + 2
            if (len(words) == 0 .or. index(words, '#') == 1) cycle
            equals = index(words, '=')
            if (equals < 2) then
                write (number, '(i0)') line
                status = status_fail(STD_ERR_FORMAT, file//', line '//trim(number)//': "name = value" is expected')
                return
            end if
            call add(settings, trim(words(:equals - 1)), trim(adjustl(words(equals + 1:))))
        end do
    end subroutine settings_read

    pure function visible(line) result(text)
        !! Tabs and the end of lines of Windows as blanks.
        character(len=*), intent(in) :: line
        character(len=len(line)) :: text
        integer :: k

        text = line
        do k = 1, len(line)
            if (iachar(line(k:k)) < 32) text(k:k) = ' '
        end do
    end function visible

    subroutine add(settings, name, value)
        !! The last one of the same name counts.
        type(settings_t), intent(inout) :: settings
        character(len=*), intent(in) :: name, value
        type(setting_t), allocatable :: more(:)
        integer :: k

        do k = 1, settings%n
            if (settings%list(k)%name == name) exit
        end do
        if (k > size(settings%list)) then
            allocate (more(2*settings%n))
            more(:settings%n) = settings%list
            call move_alloc(more, settings%list)
        end if
        settings%n = max(settings%n, k)
        settings%list(k)%name = name
        settings%list(k)%value = value
    end subroutine add

    subroutine setting_text(settings, name, usual, value)
        type(settings_t), intent(inout) :: settings
        character(len=*), intent(in) :: name, usual
        character(len=:), allocatable, intent(out) :: value
        integer :: k

        value = usual
        do k = 1, settings%n
            if (settings%list(k)%name /= name) cycle
            settings%list(k)%is_used = .true.
            value = settings%list(k)%value
        end do
    end subroutine setting_text

    integer(int64) function setting_number(settings, name, usual, least, most) result(number)
        type(settings_t), intent(inout) :: settings
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: usual, least, most
        character(len=:), allocatable :: value
        integer :: code

        number = usual
        call setting_text(settings, name, '', value)
        if (len(value) == 0) return
        code = verify(value, '-0123456789')
        if (code == 0) read (value, *, iostat=code) number
        if (code == 0 .and. number >= least .and. number <= most) return
        number = usual
        call note(settings, name//' = '//value//' is not possible')
    end function setting_number

    logical function setting_flag(settings, name, usual) result(flag)
        !! "yes" or "no".
        type(settings_t), intent(inout) :: settings
        character(len=*), intent(in) :: name
        logical, intent(in) :: usual
        character(len=:), allocatable :: value

        call setting_text(settings, name, merge('yes', 'no ', usual), value)
        flag = value == 'yes'
        if (.not. flag .and. value /= 'no') call note(settings, name//' has to be yes or no')
    end function setting_flag

    subroutine note(settings, trouble)
        type(settings_t), intent(inout) :: settings
        character(len=*), intent(in) :: trouble

        if (.not. allocated(settings%trouble)) settings%trouble = trouble
    end subroutine note

    subroutine settings_check(settings, status)
        !! After the program has asked for all of them.
        type(settings_t), intent(in) :: settings
        type(status_t), intent(out) :: status
        integer :: k

        if (allocated(settings%trouble)) then
            status = status_fail(STD_ERR_FORMAT, settings%trouble)
            return
        end if
        do k = 1, settings%n
            if (settings%list(k)%is_used) cycle
            status = status_fail(STD_ERR_FORMAT, 'there is no setting '//settings%list(k)%name)
            return
        end do
    end subroutine settings_check

end module dat_settings
