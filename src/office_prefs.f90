module office_prefs
    !! What fortoffice keeps between sessions: the documents opened last, and
    !! a recovery copy of each document with unsaved changes, written while
    !! it is edited and removed once it is saved or its changes discarded. A
    !! copy found when the document opens again means the last session ended
    !! before that.
    use iso_fortran_env, only: int8
    use fortstd, only: read_file, write_file, status_t, str_to_bytes
    use fortui_files, only: file_make_dirs
    implicit none
    private

    public :: recent_add, recent_list, recovery_path, recovery_exists, recovery_drop, recovery_ready, prefs_use_dir

    ! a folder for both, instead of the platform's (tests, portable use)
    character(len=:), allocatable, save :: root

    integer, parameter :: MAX_RECENT = 10

contains

    subroutine prefs_use_dir(dir)
        !! Keep the documents list and recovery copies under `dir`.
        character(*), intent(in) :: dir
        root = dir
    end subroutine prefs_use_dir

    function config_dir() result(dir)
        !! $XDG_CONFIG_HOME/fortoffice, ~/.config/fortoffice, on macOS
        !! ~/Library/Application Support/fortoffice.
        character(len=:), allocatable :: dir
        if (allocated(root)) then
            dir = root
            return
        end if
        dir = base_dir("XDG_CONFIG_HOME", ".config", "Library/Application Support")
    end function config_dir

    function cache_dir() result(dir)
        character(len=:), allocatable :: dir
        if (allocated(root)) then
            dir = root
            return
        end if
        dir = base_dir("XDG_CACHE_HOME", ".cache", "Library/Caches")
    end function cache_dir

    function base_dir(var, linux, mac) result(dir)
        character(*), intent(in) :: var, linux, mac
        character(len=:), allocatable :: dir
        character(len=1024) :: v
        integer :: n
        call get_environment_variable(var, v, n)
        if (n > 0) then
            dir = trim(v) // "/fortoffice"
            return
        end if
        call get_environment_variable("HOME", v, n)
        if (n == 0) v = "."
#ifdef __APPLE__
        dir = trim(v) // "/" // mac // "/fortoffice"
        if (len(linux) < 0) continue
#else
        dir = trim(v) // "/" // linux // "/fortoffice"
        if (len(mac) < 0) continue
#endif
    end function base_dir

    subroutine recent_list(paths, n)
        !! The documents opened last, newest first.
        character(len=1024), intent(out) :: paths(MAX_RECENT)
        integer, intent(out) :: n
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        character(len=:), allocatable :: text
        integer :: pos, eol
        paths = ""
        n = 0
        call read_file(config_dir() // "/recent", bytes, st)
        if (.not. st%ok()) return
        allocate (character(len=size(bytes)) :: text)
        text = transfer(bytes, text)
        pos = 1
        do while (pos <= len(text) .and. n < MAX_RECENT)
            eol = index(text(pos:), achar(10))
            if (eol == 0) eol = len(text) - pos + 2
            if (eol > 1) then
                n = n + 1
                paths(n) = text(pos:pos + eol - 2)
            end if
            pos = pos + eol
        end do
    end subroutine recent_list

    subroutine recent_add(path)
        !! `path` at the top of the documents opened last.
        character(*), intent(in) :: path
        character(len=1024) :: paths(MAX_RECENT)
        character(len=:), allocatable :: text
        integer :: n, k
        type(status_t) :: st
        if (len_trim(path) == 0) return
        call recent_list(paths, n)
        text = trim(path) // achar(10)
        do k = 1, n
            if (trim(paths(k)) == trim(path)) cycle
            if (k == MAX_RECENT) exit
            text = text // trim(paths(k)) // achar(10)
        end do
        if (.not. file_make_dirs(config_dir())) return
        call write_file(config_dir() // "/recent", str_to_bytes(text), st)
    end subroutine recent_add

    function recovery_path(path) result(r)
        !! The recovery copy of the document at `path` ("" an untitled one).
        character(*), intent(in) :: path
        character(len=:), allocatable :: r, key
        integer :: k
        key = path
        if (len(key) == 0) key = "untitled.docx"
        do k = 1, len(key)
            if (key(k:k) == "/" .or. key(k:k) == "\" .or. key(k:k) == ":") key(k:k) = "%"
        end do
        r = cache_dir() // "/recovery/" // key
        if (index(r, ".docx", back=.true.) /= len(r) - 4) r = r // ".docx"
    end function recovery_path

    logical function recovery_exists(path)
        character(*), intent(in) :: path
        inquire (file=recovery_path(path), exist=recovery_exists)
    end function recovery_exists

    subroutine recovery_drop(path)
        !! The recovery copy removed, where there is one.
        character(*), intent(in) :: path
        integer :: u, ios
        if (.not. recovery_exists(path)) return
        open (newunit=u, file=recovery_path(path), status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
    end subroutine recovery_drop

    logical function recovery_ready() result(ok)
        !! The folder of recovery copies, made where it is missing.
        ok = file_make_dirs(cache_dir() // "/recovery")
    end function recovery_ready

end module office_prefs
