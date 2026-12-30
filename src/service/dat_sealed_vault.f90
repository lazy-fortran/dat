module dat_sealed_vault
    !! A vault in a folder: one file for each name, encrypted with AES-256-GCM
    !! by fortstor. The key lies in a file of its own, best on another disk or
    !! where the system keeps secrets.
    !!
    !! File: "datseal1", 12 random bytes (nonce), 16 bytes (tag), the text. The
    !! tag also covers the name, so that files cannot be exchanged. A thief of
    !! the folder reads nothing. Someone who can write there can bring back an
    !! older file, which this does not notice.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_ARGUMENT, STD_ERR_FORMAT, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_exists, file_read_all, file_remove, file_write_all, folder_create, folder_exists, folder_list, &
        random_bytes
    use dat_vault, only: vault_t
    use gcm, only: gcm_key, open_bytes, seal_bytes, start_gcm
    implicit none
    private

    public :: sealed_vault_open

    character(len=*), parameter :: MAGIC = 'datseal1', ENDING = '.sealed'
    integer, parameter :: NONCE = len(MAGIC), TAG = NONCE + 12, TEXT_BEGINS = TAG + 16

    type, extends(vault_t), public :: sealed_vault_t
        character(len=:), allocatable, private :: folder
        type(gcm_key), private :: key
        logical, private :: is_open = .false.
        type(lock_t), private :: lock
    contains
        procedure :: read => sealed_read
        procedure :: write => sealed_write
    end type sealed_vault_t

contains

    subroutine sealed_vault_open(vault, folder, key_file, status)
        !! Makes a key for a new vault. A key that is missing for a vault that
        !! has texts is an error, since a new one would not open them.
        type(sealed_vault_t), intent(out) :: vault
        character(len=*), intent(in) :: folder, key_file
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: secret
        logical :: has_texts

        if (.not. folder_exists(folder)) call folder_create(folder, status)
        if (.not. status%ok()) return
        if (.not. file_exists(key_file)) then
            call look_for_texts(folder, has_texts, status)
            if (status%ok() .and. has_texts) &
                status = status_fail(STD_ERR_NOT_FOUND, 'the key '//key_file//' of '//folder//' is missing')
            if (.not. status%ok()) return
            allocate (character(len=32) :: secret)
            call random_bytes(secret, 32_int64, status)
            if (status%ok()) call file_write_all(key_file, secret, status, permissions=int(o'600'), permanent=.true.)
            if (.not. status%ok()) return
        end if
        call file_read_all(key_file, secret, status)
        if (.not. status%ok()) return
        if (len(secret) /= 32) then
            status = status_fail(STD_ERR_FORMAT, key_file//' does not have the 32 bytes of a key')
            return
        end if
        call start_gcm(vault%key, bytes_of(secret))
        secret(:) = ' '
        call remove_halves(folder)
        vault%folder = folder
        vault%is_open = .true.
    end subroutine sealed_vault_open

    subroutine remove_halves(folder)
        !! What a program left that was killed while it wrote.
        character(len=*), intent(in) :: folder
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k

        call folder_list(folder, names, kinds, status)
        do k = 1, names%n
            if (index(names%items(k)%s, ENDING//'.tmp-') > 0) call file_remove(folder//'/'//names%items(k)%s, status)
        end do
    end subroutine remove_halves

    subroutine look_for_texts(folder, has_texts, status)
        character(len=*), intent(in) :: folder
        logical, intent(out) :: has_texts
        type(status_t), intent(out) :: status
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer :: k

        has_texts = .false.
        call folder_list(folder, names, kinds, status)
        do k = 1, names%n
            if (index(names%items(k)%s, ENDING) > 0) has_texts = .true.
        end do
    end subroutine look_for_texts

    pure function bytes_of(text) result(bytes)
        character(len=*), intent(in) :: text
        character(len=1) :: bytes(len(text))
        integer :: k

        do k = 1, len(text)
            bytes(k) = text(k:k)
        end do
    end function bytes_of

    subroutine text_of(bytes, text)
        character(len=1), intent(in) :: bytes(:)
        character(len=*), intent(inout) :: text
        integer :: k

        do k = 1, size(bytes)
            text(k:k) = bytes(k)
        end do
    end subroutine text_of

    logical function is_name(name)
        !! No name leads out of the folder.
        character(len=*), intent(in) :: name

        is_name = len(name) > 0 .and. len(name) <= 64 .and. &
            verify(name, 'abcdefghijklmnopqrstuvwxyz0123456789-') == 0
    end function is_name

    subroutine sealed_read(self, name, text, is_there, status)
        class(sealed_vault_t), intent(inout) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: is_there
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: sealed
        character(len=1), allocatable :: bytes(:)
        logical :: is_valid

        text = ''
        is_there = .false.
        if (.not. is_name(name) .or. .not. self%is_open) then
            status = status_fail(STD_ERR_ARGUMENT, 'no name for a vault: '//name)
            return
        end if
        associate (path => self%folder//'/'//name//ENDING)
            is_there = file_exists(path)
            if (.not. is_there) return
            call file_read_all(path, sealed, status)
        end associate
        if (.not. status%ok()) return
        is_valid = len(sealed) >= TEXT_BEGINS
        if (is_valid) is_valid = sealed(:NONCE) == MAGIC
        if (is_valid) then
            bytes = bytes_of(sealed(TEXT_BEGINS + 1:))
            call open_bytes(self%key, bytes_of(sealed(NONCE + 1:TAG)), bytes_of(MAGIC//name), bytes, &
                bytes_of(sealed(TAG + 1:TEXT_BEGINS)), is_valid)
        end if
        if (.not. is_valid) then
            status = status_fail(STD_ERR_FORMAT, name//ENDING//' is damaged or has another key')
            return
        end if
        deallocate (text)
        allocate (character(len=size(bytes)) :: text)
        call text_of(bytes, text)
    end subroutine sealed_read

    subroutine sealed_write(self, name, text, status)
        class(sealed_vault_t), intent(inout) :: self
        character(len=*), intent(in) :: name, text
        type(status_t), intent(out) :: status
        character(len=1), allocatable :: bytes(:)
        character(len=1) :: mark(16)
        character(len=12) :: fresh
        character(len=:), allocatable :: sealed

        if (.not. is_name(name) .or. .not. self%is_open) then
            status = status_fail(STD_ERR_ARGUMENT, 'no name for a vault: '//name)
            return
        end if
        call random_bytes(fresh, 12_int64, status)
        if (.not. status%ok()) return
        bytes = bytes_of(text)
        call seal_bytes(self%key, bytes_of(fresh), bytes_of(MAGIC//name), bytes, mark)
        allocate (character(len=TEXT_BEGINS + len(text)) :: sealed)
        sealed(:NONCE) = MAGIC
        sealed(NONCE + 1:TAG) = fresh
        call text_of(mark, sealed(TAG + 1:TEXT_BEGINS))
        call text_of(bytes, sealed(TEXT_BEGINS + 1:))
        call lock_take(self%lock)
        call file_write_all(self%folder//'/'//name//ENDING, sealed, status, permissions=int(o'600'), permanent=.true.)
        call lock_give(self%lock)
    end subroutine sealed_write

end module dat_sealed_vault
