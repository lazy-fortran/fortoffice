module office_mcp
    !! `fortoffice mcp`: the office tools over MCP. A tool call on a file that
    !! an open fortoffice window holds goes to that window, so the user sees
    !! the edit at once and can undo it; any other file is opened, the tool
    !! runs, and an edit is saved.
    use fortmcp, only: mcp_server_t, mcp_server_init, mcp_server_add_tool, mcp_server_run, mcp_extract_param
    use office_api, only: api_windows, api_forget
    use fortui_files, only: file_absolute
    use forty_brain, only: json_value, brain_images
    use office_tools, only: N_TOOLS, tool_name, tool_description, tool_schema, tool_annotations, tool_run_file
    use fortstd_json_build, only: json_escape_string
    use fortui_http_client, only: http_request, http_response_t
    implicit none
    private

    character(*), parameter :: OPEN_DESCRIPTION = "The documents open in fortoffice windows now: each " // &
        "file with its kind (document, presentation, workbook) and state (the slide show's slide and click, " // &
        "unsaved changes). Tools on these files act in their windows at once, visible to the user and " // &
        "undoable there; office_present drives a deck's slide show."

    public :: office_mcp_serve, office_mcp_action, office_tool_cli, window_gone

contains

    subroutine office_mcp_serve()
        type(mcp_server_t) :: s
        integer :: k
        call mcp_server_init(s, "fortoffice", "Office documents: Word, OpenDocument, PowerPoint and Excel files " // &
            "read, found, edited, rendered and exported.")
        do k = 1, N_TOOLS
            call mcp_server_add_tool(s, tool_name(k), tool_description(k), tool_schema(k, .true.), &
                tool_annotations(k))
        end do
        call mcp_server_add_tool(s, "office_open", OPEN_DESCRIPTION, &
            '{"type":"object","properties":{},"additionalProperties":false}', &
            '{"readOnlyHint":true,"openWorldHint":false}')
        call mcp_server_run(s, office_mcp_action)
    end subroutine office_mcp_serve

    subroutine office_mcp_action(action, params, response, is_error)
        !! Tool `action` with the call's params (its arguments under
        !! "arguments").
        character(len=*), intent(in) :: action, params
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: args, images
        call mcp_extract_param(params, "arguments", args)
        if (len_trim(args) == 0) args = "{}"
        if (action == "office_open") then
            response = open_documents()
            is_error = .false.
            return
        end if
        if (.not. in_window(action, args, response, is_error)) call tool_run_file(action, args, response, is_error)
        ! rendered pages go to the agent as images it can look at
        if (action == "office_render" .and. .not. is_error) then
            images = brain_images(response, .true.)
            if (len(images) > 0) response = '{"content":[{"type":"text","text":"' // &
                json_escape_string(response) // '"},' // images // '],"isError":false}'
        end if
    end subroutine office_mcp_action

    subroutine office_tool_cli(name, args_file)
        !! `fortoffice tool --list`: the app as forty knows it (its file
        !! types and tools with the verbs they serve); `fortoffice tool NAME
        !! ARGS-FILE`: the tool on the file its JSON arguments name (in the
        !! window that holds it, if one does), the answer as JSON.
        use fortstd, only: status_t, read_file
        use fortstd_json_build, only: json_escape_string
        character(*), intent(in) :: name, args_file
        character(len=:), allocatable :: args, response, verb
        integer(kind=1), allocatable :: bytes(:)
        type(status_t) :: st
        logical :: is_error
        integer :: k
        if (name == "--list") then
            response = '{"app":"fortoffice","extensions":["docx","dotx","odt","pptx","potx","xlsx","ods","doc",' // &
                '"ppt","xls"],"tools":['
            do k = 1, N_TOOLS
                if (k > 1) response = response // ","
                verb = tool_name(k)
                ! office_read serves the verb read
                verb = verb(8:)
                response = response // '{"verb":"' // verb // '","name":"' // tool_name(k) // &
                    '","description":"' // json_escape_string(tool_description(k)) // '","inputSchema":' // &
                    tool_schema(k, .true.) // ',"annotations":' // tool_annotations(k) // '}'
            end do
            ! the documents open in windows, a tool without a file
            response = response // ',{"verb":"open","name":"office_open","description":"' // &
                json_escape_string(OPEN_DESCRIPTION) // '","inputSchema":{"type":"object","properties":{},' // &
                '"additionalProperties":false},"annotations":{"readOnlyHint":true,"openWorldHint":false}}'
            write (*, '(a)') response // ']}'
            return
        end if
        if (name == "office_open") then
            write (*, '(a)') '{"result":"' // json_escape_string(open_documents()) // '","error":false}'
            return
        end if
        call read_file(args_file, bytes, st)
        if (.not. st%ok()) then
            write (*, '(a)') '{"result":"' // json_escape_string("Cannot read the arguments: " // st%message) // &
                '","error":true}'
            return
        end if
        allocate (character(len=size(bytes)) :: args)
        do k = 1, size(bytes)
            args(k:k) = achar(iand(int(bytes(k)), 255))
        end do
        if (.not. in_window(name, args, response, is_error)) call tool_run_file(name, args, response, is_error)
        write (*, '(a)') '{"result":"' // json_escape_string(response) // '","error":' // &
            trim(merge("true ", "false", is_error)) // '}'
    end subroutine office_tool_cli

    logical function in_window(name, args, response, is_error) result(done)
        !! The call answered by the running window that holds the file (any
        !! window when no file is named and only one runs). A file that a
        !! window holds is never edited behind it: when that window does not
        !! answer, the call fails.
        character(*), intent(in) :: name, args
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: path, held, url
        character(len=64), allocatable :: urls(:), keys(:)
        character(len=512), allocatable :: files(:)
        type(http_response_t) :: r
        integer :: k, found, alive
        done = .false.
        is_error = .false.
        response = ""
        path = json_value(args, "file")
        if (len_trim(path) > 0) path = file_absolute(trim(path))
        call api_windows(urls, keys, files)
        found = 0
        alive = 0
        do k = 1, size(urls)
            ! forget a window only when its port refuses connections, never when it is busy
            if (len_trim(path) > 0) then
                call http_request("GET", trim(urls(k)) // "/commands?path=" // encode(path), r, &
                    headers=bearer(keys(k)), timeout_ms=5000)
            else
                call http_request("GET", trim(urls(k)) // "/commands", r, headers=bearer(keys(k)), timeout_ms=3000)
            end if
            if (len(r%error) > 0 .or. r%code /= 200) then
                if (window_gone(r%error)) call api_forget(trim(files(k)))
                cycle
            end if
            alive = alive + 1
            held = json_value(r%body, "path")
            if (len_trim(path) == 0) then
                found = k
            else if (len(held) > 0) then
                if (file_absolute(held) == path) found = k
            end if
            if (found == k .and. len_trim(path) > 0) exit
        end do
        if (found == 0) return
        if (len_trim(path) == 0 .and. alive > 1) return
        url = trim(urls(found)) // "/tool?name=" // encode(name)
        if (len_trim(path) > 0) url = url // "&path=" // encode(json_value(r%body, "path"))
        call http_request("POST", url, r, body=args, content_type="application/json", headers=bearer(keys(found)), &
            timeout_ms=60000)
        done = .true.
        if (len(r%error) > 0 .or. r%code /= 200) then
            response = "Not done: the fortoffice window that has this file open did not answer; the file is " // &
                "not edited behind it."
            is_error = .true.
            return
        end if
        response = json_value(r%body, "result")
        is_error = json_value(r%body, "error") == "true"
    contains
        function bearer(key) result(h)
            character(*), intent(in) :: key
            character(len=:), allocatable :: h
            h = "Authorization: Bearer " // trim(key) // achar(13) // achar(10)
        end function bearer
    end function in_window

    function open_documents() result(out)
        !! The documents of all running windows, a line each.
        character(len=:), allocatable :: out, list, one
        character(len=64), allocatable :: urls(:), keys(:)
        character(len=512), allocatable :: files(:)
        type(http_response_t) :: r
        integer :: k, a, b
        out = ""
        call api_windows(urls, keys, files)
        do k = 1, size(urls)
            call http_request("GET", trim(urls(k)) // "/documents", r, headers="Authorization: Bearer " // &
                trim(keys(k)) // achar(13) // achar(10), timeout_ms=5000)
            if (window_gone(r%error)) call api_forget(trim(files(k)))
            if (len(r%error) > 0 .or. r%code /= 200) cycle
            list = r%body
            a = 1
            do
                b = index(list(a:), '{"file":')
                if (b == 0) exit
                a = a + b - 1
                one = list(a:a + index(list(a:), "}") - 1)
                out = out // json_value(one, "file") // " (" // json_value(one, "kind") // ")"
                if (len(json_value(one, "state")) > 0) out = out // ": " // json_value(one, "state")
                out = out // achar(10)
                a = a + 1
            end do
        end do
        if (len(out) == 0) out = "No document is open in a fortoffice window."
    end function open_documents

    logical function window_gone(err) result(gone)
        !! True only when the window's port refuses connections; a timeout means
        !! the window is busy loading or rendering and must not be forgotten.
        character(*), intent(in) :: err
        gone = index(err, "cannot connect") > 0
    end function window_gone

    function encode(t) result(e)
        !! t percent-encoded for a URL's query.
        character(*), intent(in) :: t
        character(len=:), allocatable :: e
        character(len=3) :: hx
        integer :: k, c
        e = ""
        do k = 1, len(t)
            c = iachar(t(k:k))
            if ((c >= 48 .and. c <= 57) .or. (c >= 65 .and. c <= 90) .or. (c >= 97 .and. c <= 122) .or. &
                t(k:k) == "-" .or. t(k:k) == "_" .or. t(k:k) == "." .or. t(k:k) == "/") then
                e = e // t(k:k)
            else
                write (hx, '("%",z2.2)') c
                e = e // hx
            end if
        end do
    end function encode

end module office_mcp
