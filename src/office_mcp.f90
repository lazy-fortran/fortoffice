module office_mcp
    !! `fortoffice mcp`: the office tools over MCP. A tool call on a file that
    !! an open fortoffice window holds goes to that window, so the user sees
    !! the edit at once and can undo it; any other file is opened, the tool
    !! runs, and an edit is saved.
    use fortmcp, only: mcp_server_t, mcp_server_init, mcp_server_add_tool, mcp_server_run, mcp_extract_param
    use office_api, only: api_address
    use forty_brain, only: json_value, brain_images
    use office_tools, only: N_TOOLS, tool_name, tool_description, tool_schema, tool_annotations, tool_run_file
    use fortstd_json_build, only: json_escape_string
    use fortui_http_client, only: http_request, http_response_t
    implicit none
    private

    public :: office_mcp_serve, office_mcp_action, office_tool_cli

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
            response = '{"app":"fortoffice","extensions":["docx","dotx","odt","pptx","potx","xlsx","ods"],"tools":['
            do k = 1, N_TOOLS
                if (k > 1) response = response // ","
                verb = tool_name(k)
                ! office_read serves the verb read
                verb = verb(8:)
                response = response // '{"verb":"' // verb // '","name":"' // tool_name(k) // &
                    '","description":"' // json_escape_string(tool_description(k)) // '","inputSchema":' // &
                    tool_schema(k, .true.) // ',"annotations":' // tool_annotations(k) // '}'
            end do
            write (*, '(a)') response // ']}'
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
        !! The call answered by the running window that holds the file, if
        !! there is one.
        character(*), intent(in) :: name, args
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: url, key, path
        type(http_response_t) :: r
        logical :: ok
        done = .false.
        is_error = .false.
        response = ""
        path = json_value(args, "file")
        call api_address(url, key, ok)
        if (.not. ok) return
        ! a window that does not answer at once is gone (its api file stale)
        call http_request("GET", url // "/commands", r, headers="Authorization: Bearer " // key // achar(13) // &
            achar(10), timeout_ms=2000)
        if (len(r%error) > 0 .or. r%code /= 200) return
        ! without a file: the window's own document
        url = url // "/tool?name=" // encode(name)
        if (len_trim(path) > 0) url = url // "&path=" // encode(trim(path))
        call http_request("POST", url, r, body=args, content_type="application/json", &
            headers="Authorization: Bearer " // key // achar(13) // achar(10), timeout_ms=60000)
        if (len(r%error) > 0 .or. r%code /= 200) return
        response = json_value(r%body, "result")
        is_error = json_value(r%body, "error") == "true"
        done = .true.
    end function in_window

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
