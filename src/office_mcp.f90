module office_mcp
    !! `fortoffice mcp`: one MCP tool, `fortoffice`, over stdio, with helpy's
    !! action names. Arguments: `path`, and `query` for docx_find. The app_*
    !! actions work in the running window through its local API (setting
    !! `api` on): its commands, its text, and the tools Punchy has, under the
    !! same rules (`name` and `arguments`, a JSON object as text).
    use fortstd, only: status_t
    use fortmcp, only: mcp_server_t, mcp_server_init, mcp_server_add_action, mcp_server_run, &
        mcp_extract_param
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
    use office_api, only: api_address
    use office_punchy_brain, only: json_value
    use fortui_http_client, only: http_request, http_response_t
    implicit none
    private

    public :: office_mcp_serve, office_mcp_action

contains

    subroutine office_mcp_serve()
        type(mcp_server_t) :: s
        call mcp_server_init(s, "fortoffice", "Word documents read by fortoffice: paragraphs, " // &
            "outline, page count and search. Arguments: path (absolute), query for docx_find.")
        call mcp_server_add_action(s, "docx_read", "Body paragraphs with id, index, style and text")
        call mcp_server_add_action(s, "docx_outline", "Headings with their levels")
        call mcp_server_add_action(s, "docx_info", "Pages, paragraphs, tables, images and sections")
        call mcp_server_add_action(s, "docx_find", "Paragraphs containing query, ignoring case")
        call mcp_server_add_action(s, "app_commands", "The open window's document and its commands")
        call mcp_server_add_action(s, "app_text", "The open window's document text")
        call mcp_server_add_action(s, "app_tool", "A tool in the open window: name run_command (arguments " // &
            "{""id"":...}), read_document ({""part"":outline|text|selection}), insert_text ({""text"":...}), " // &
            "add_paragraph ({""text"":...,""after"":N}), find ({""text"":...}), go_to ({""where"":...})")
        call mcp_server_run(s, office_mcp_action)
    end subroutine office_mcp_serve

    subroutine office_mcp_action(action, params, response, is_error)
        character(len=*), intent(in) :: action, params
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: path, query, verb
        type(ui_measurer_t) :: m
        type(status_t) :: st
        call mcp_extract_param(params, "arguments.path", path)
        call mcp_extract_param(params, "arguments.query", query)
        is_error = .true.
        if (action(1:min(4, len(action))) == "app_") then
            call app_action(action, params, response, is_error)
            return
        end if
        select case (action)
        case ("docx_read", "docx_outline", "docx_info", "docx_find")
            verb = action(6:)
        case default
            response = "unknown action " // action // " (docx_read, docx_outline, docx_info, docx_find)"
            return
        end select
        if (len_trim(path) == 0) then
            response = "missing argument: path"
            return
        end if
        call docx_command(verb, trim(path), trim(query), .true., m, response, st)
        if (.not. st%ok()) then
            response = st%message
            return
        end if
        is_error = .false.
    end subroutine office_mcp_action

    subroutine app_action(action, params, response, is_error)
        !! An app_* action through the running window's API.
        character(*), intent(in) :: action, params
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: url, key, name, args, path, q
        type(http_response_t) :: r
        logical :: ok
        is_error = .true.
        call api_address(url, key, ok)
        if (.not. ok) then
            response = "no fortoffice window serves the API: start fortoffice with the setting api=on"
            return
        end if
        ! the values decoded (fortmcp hands them over with their escapes)
        path = json_value(params, "arguments.path")
        q = ""
        if (len_trim(path) > 0) q = "path=" // encode(trim(path))
        select case (action)
        case ("app_commands")
            call http_request("GET", url // "/commands?" // q, r, headers=bearer(key), timeout_ms=5000)
        case ("app_text")
            call http_request("GET", url // "/text?" // q, r, headers=bearer(key), timeout_ms=5000)
        case ("app_tool")
            name = json_value(params, "arguments.name")
            args = json_value(params, "arguments.arguments")
            if (len_trim(args) == 0) args = "{}"
            call http_request("POST", url // "/tool?name=" // encode(trim(name)) // "&" // q, r, body=args, &
                content_type="application/json", headers=bearer(key), timeout_ms=30000)
        case default
            response = "unknown action " // action
            return
        end select
        if (len(r%error) > 0) then
            response = "the window did not answer: " // r%error
            return
        end if
        response = r%body
        is_error = r%code /= 200
    contains
        function bearer(k) result(h)
            character(*), intent(in) :: k
            character(len=:), allocatable :: h
            h = "Authorization: Bearer " // k // achar(13) // achar(10)
        end function bearer

        function encode(t) result(e)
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
    end subroutine app_action

end module office_mcp
