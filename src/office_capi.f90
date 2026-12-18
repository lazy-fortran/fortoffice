module office_capi
    !! The C interface (include/fortoffice.h): documents behind integer
    !! handles that are checked on every call, text as UTF-8 into caller
    !! buffers, status codes (0 success), the last error per thread of calls.
    use iso_c_binding, only: c_int, c_char, c_size_t, c_null_char
    use fortstd, only: status_t, handle_table_t, c_string, c_copy_out
    use office_blank, only: open_docx_file
    use fortooxml, only: docx_t, docx_open_file, docx_para_text, docx_body_paras
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
    use office_mcp, only: office_mcp_action
    use fortstd_json_build, only: json_escape_string
    implicit none
    private

    integer(c_int), parameter :: OK = 0, ERR_HANDLE = 1, ERR_OPEN = 2, ERR_RANGE = 3, ERR_COMMAND = 4

    type :: slot_t
        type(docx_t) :: doc
        integer, allocatable :: paras(:)
    end type slot_t

    ! open documents: handles checked by the table, documents by its slots
    type(handle_table_t), save :: handles
    type(slot_t), allocatable, save :: slots(:)
    ! the error of a call without a handle (open, command)
    character(len=:), allocatable, save :: last_error

contains

    integer(c_int) function c_open(path, handle) bind(C, name="fortoffice_docx_open") result(rc)
        character(kind=c_char), intent(in) :: path(*)
        integer(c_int), intent(out) :: handle
        type(status_t) :: st
        type(slot_t), allocatable :: grown(:)
        type(docx_t) :: doc
        integer :: k
        handle = 0
        call open_docx_file(c_string(path), doc, st)
        if (.not. st%ok()) then
            last_error = st%message
            rc = ERR_OPEN
            return
        end if
        handle = handles%open(k)
        if (handle == 0) then
            last_error = handles%error(0_c_int)
            rc = ERR_OPEN
            return
        end if
        if (.not. allocated(slots)) allocate (slots(8))
        if (k > size(slots)) then
            allocate (grown(max(2 * size(slots), k)))
            grown(1:size(slots)) = slots
            call move_alloc(grown, slots)
        end if
        slots(k)%doc = doc
        slots(k)%paras = docx_body_paras(slots(k)%doc)
        rc = OK
    end function c_open

    integer(c_int) function c_close(handle) bind(C, name="fortoffice_docx_close") result(rc)
        integer(c_int), value :: handle
        integer :: k
        k = slot_of(handle, rc)
        if (rc /= OK) return
        slots(k) = slot_t()
        if (handles%close(handle)) continue
    end function c_close

    integer(c_int) function c_count(handle, n) bind(C, name="fortoffice_docx_paragraph_count") result(rc)
        integer(c_int), value :: handle
        integer(c_int), intent(out) :: n
        integer :: k
        n = 0
        k = slot_of(handle, rc)
        if (rc /= OK) return
        n = int(size(slots(k)%paras), c_int)
    end function c_count

    integer(c_int) function c_text(handle, index, out, cap, needed) &
            bind(C, name="fortoffice_docx_paragraph_text") result(rc)
        !! Body paragraph `index` (0-based) as UTF-8, NUL-terminated, cut to
        !! `cap`; `needed` is the size that holds all of it.
        integer(c_int), value :: handle, index
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        integer(c_size_t), intent(out) :: needed
        integer :: k
        needed = 0
        k = slot_of(handle, rc)
        if (rc /= OK) return
        if (index < 0 .or. index >= size(slots(k)%paras)) then
            call handles%fail(handle, "paragraph index out of range")
            last_error = "paragraph index out of range"
            rc = ERR_RANGE
            return
        end if
        call c_copy_out(docx_para_text(slots(k)%doc, slots(k)%paras(index + 1)), out, cap, needed)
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
        call docx_command(c_string(verb), c_string(path), c_string(arg), json /= 0, m, text, st)
        if (.not. st%ok()) then
            last_error = st%message
            rc = ERR_COMMAND
            return
        end if
        call c_copy_out(text, out, cap, needed)
        rc = OK
    end function c_command

    integer(c_int) function c_app_tool(name, arguments, out, cap, needed) &
            bind(C, name="fortoffice_app_tool") result(rc)
        !! A tool in the running fortoffice window (its local API on), as
        !! `fortoffice mcp`'s app_tool: its JSON answer.
        character(kind=c_char), intent(in) :: name(*), arguments(*)
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        integer(c_size_t), intent(out) :: needed
        character(len=:), allocatable :: text
        logical :: failed
        needed = 0
        call office_mcp_action("app_tool", '{"arguments":{"name":"' // json_escape_string(c_string(name)) // &
            '","arguments":"' // json_escape_string(c_string(arguments)) // '"}}', text, failed)
        if (failed) then
            last_error = text
            rc = ERR_COMMAND
            return
        end if
        call c_copy_out(text, out, cap, needed)
        rc = OK
    end function c_app_tool

    integer(c_size_t) function c_error(out, cap) bind(C, name="fortoffice_last_error") result(needed)
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), value :: cap
        if (.not. allocated(last_error)) last_error = ""
        call c_copy_out(last_error, out, cap, needed)
    end function c_error

    integer function slot_of(handle, rc) result(k)
        !! The slot of an open handle; ERR_HANDLE (and the last error) for a
        !! closed, foreign or made-up one.
        integer(c_int), intent(in) :: handle
        integer(c_int), intent(out) :: rc
        k = handles%slot(handle)
        rc = OK
        if (k > 0) then
            if (allocated(slots)) then
                if (k <= size(slots)) return
            end if
        end if
        k = 0
        rc = ERR_HANDLE
        last_error = "not an open document handle: " // handles%error(0_c_int)
    end function slot_of

end module office_capi
