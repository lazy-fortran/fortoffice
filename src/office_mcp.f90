module office_mcp
    !! `fortoffice mcp`: one MCP tool, `fortoffice`, over stdio, with helpy's
    !! action names. Arguments: `path`, and `query` for docx_find.
    use fortstd, only: status_t
    use fortmcp, only: mcp_server_t, mcp_server_init, mcp_server_add_action, mcp_server_run, &
        mcp_extract_param
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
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

end module office_mcp
