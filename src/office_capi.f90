module office_capi
    !! The C interface (include/fortoffice.h): documents behind integer
    !! handles that are checked on every call, text as UTF-8 into caller
    !! buffers, status codes (0 success), the last error per thread of calls.
    use iso_c_binding, only: c_int, c_char, c_size_t, c_null_char
    use fortstd, only: status_t
    use fortooxml, only: docx_t, docx_open_file, docx_para_text, docx_body_paras
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
    implicit none
    private

    integer(c_int), parameter :: OK = 0, ERR_HANDLE = 1, ERR_OPEN = 2, ERR_RANGE = 3, ERR_COMMAND = 4

    type :: slot_t
        logical :: used = .false.
        type(docx_t) :: doc
        integer, allocatable :: paras(:)
    end type slot_t

    type(slot_t), allocatable, save :: slots(:)
    character(len=:), allocatable, save :: last_error

contains

    integer(c_int) function c_open(path, handle) bind(C, name="fortoffice_docx_open") result(rc)
        character(kind=c_char), intent(in) :: path(*)
        integer(c_int), intent(out) :: handle
        type(status_t) :: st
        type(slot_t), allocatable :: grown(:)
        integer :: k
        handle = 0
        if (.not. allocated(slots)) allocate (slots(8))
        k = findloc(slots%used, .false., dim=1)
        if (k == 0) then
            allocate (grown(2 * size(slots)))
            grown(1:size(slots)) = slots
            k = size(slots) + 1
            call move_alloc(grown, slots)
        end if
        call docx_open_file(from_c(path), slots(k)%doc, st)
        if (.not. st%ok()) then
            last_error = st%message
            rc = ERR_OPEN
            return
        end if
        slots(k)%paras = docx_body_paras(slots(k)%doc)
        slots(k)%used = .true.
        handle = int(k, c_int)
        rc = OK
    end function c_open

    integer(c_int) function c_close(handle) bind(C, name="fortoffice_docx_close") result(rc)
        integer(c_int), value :: handle
        rc = check(handle)
        if (rc /= OK) return
        slots(handle) = slot_t()
    end function c_close

    integer(c_int) function c_count(handle, n) bind(C, name="fortoffice_docx_paragraph_count") result(rc)
        integer(c_int), value :: handle
        integer(c_int), intent(out) :: n
        n = 0
        rc = check(handle)
        if (rc /= OK) return
        n = int(size(slots(handle)%paras), c_int)
    end function c_count

    integer(c_int) function c_text(handle, index, out, cap, needed) &
            bind(C, name="fortoffice_docx_paragraph_text") result(rc)
        !! Body paragraph `index` (0-based) as UTF-8, NUL-terminated, cut to
        !! `cap`; `needed` is the size that holds all of it.
        integer(c_int), value :: handle, index
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        integer(c_size_t), intent(out) :: needed
        needed = 0
        rc = check(handle)
        if (rc /= OK) return
        if (index < 0 .or. index >= size(slots(handle)%paras)) then
            last_error = "paragraph index out of range"
            rc = ERR_RANGE
            return
        end if
        call to_c(docx_para_text(slots(handle)%doc, slots(handle)%paras(index + 1)), out, cap, needed)
    end function c_text

    integer(c_int) function c_command(verb, path, arg, json, out, cap, needed) &
            bind(C, name="fortoffice_docx_command") result(rc)
        !! The output of `fortoffice docx VERB PATH [ARG]` (JSON when json /= 0).
        character(kind=c_char), intent(in) :: verb(*), path(*), arg(*)
        integer(c_int), value :: json
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        integer(c_size_t), intent(out) :: needed
        character(len=:), allocatable :: text
        type(ui_measurer_t) :: m
        type(status_t) :: st
        needed = 0
        call docx_command(from_c(verb), from_c(path), from_c(arg), json /= 0, m, text, st)
        if (.not. st%ok()) then
            last_error = st%message
            rc = ERR_COMMAND
            return
        end if
        call to_c(text, out, cap, needed)
        rc = OK
    end function c_command

    integer(c_size_t) function c_error(out, cap) bind(C, name="fortoffice_last_error") result(needed)
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        if (.not. allocated(last_error)) last_error = ""
        call to_c(last_error, out, cap, needed)
    end function c_error

    integer(c_int) function check(handle) result(rc)
        integer(c_int), intent(in) :: handle
        rc = ERR_HANDLE
        last_error = "not an open document handle"
        if (.not. allocated(slots)) return
        if (handle < 1 .or. handle > size(slots)) return
        if (.not. slots(handle)%used) return
        rc = OK
    end function check

    function from_c(s) result(f)
        character(kind=c_char), intent(in) :: s(*)
        character(len=:), allocatable :: f
        integer :: n
        n = 0
        do while (s(n + 1) /= c_null_char)
            n = n + 1
        end do
        allocate (character(len=n) :: f)
        f = transfer(s(1:n), f)
    end function from_c

    subroutine to_c(text, out, cap, needed)
        character(*), intent(in) :: text
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), intent(in) :: cap
        integer(c_size_t), intent(out) :: needed
        integer :: k, n
        needed = int(len(text) + 1, c_size_t)
        if (cap <= 0) return
        n = int(min(int(len(text), c_size_t), cap - 1))
        do k = 1, n
            out(k) = text(k:k)
        end do
        out(n + 1) = c_null_char
    end subroutine to_c

end module office_capi
