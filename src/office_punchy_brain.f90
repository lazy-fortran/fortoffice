module office_punchy_brain
    !! Punchy's model: a local model behind an OpenAI-compatible endpoint
    !! (llama.cpp, Slopgate, vLLM, Ollama), asked with the document's context
    !! and the window's commands as tools. Its answer streams in as it is
    !! written; the window runs the tools it calls (BRAIN_CALLS) and hands
    !! back their results, until it answers in words (at most MAX_ROUNDS
    !! rounds).
    use fortstd_json_parse, only: json_parser_t, json_event_t, json_parser_init_strict, json_parser_next, &
        JSON_OBJECT_START, JSON_OBJECT_END, JSON_ARRAY_START, JSON_ARRAY_END, JSON_KEY, JSON_STRING, &
        JSON_INTEGER, JSON_REAL, JSON_BOOL, JSON_NULL_VAL, JSON_ERROR, JSON_END_OF_INPUT
    use fortstd_json_build, only: json_escape_string
    use fortui, only: net_stream_t, net_stream_open, net_stream_next, net_stream_close, NET_DONE, NET_FAILED, &
        NET_CANCELLED
    implicit none
    private

    public :: brain_t, brain_ask, brain_poll, brain_results, brain_cancel, brain_tools, json_pairs, pair_t, &
        json_value
    integer, parameter, public :: BRAIN_IDLE = 0, BRAIN_BUSY = 1, BRAIN_DONE = 2, BRAIN_FAILED = 3, &
        BRAIN_CALLS = 4
    integer, parameter :: MAX_ROUNDS = 8, MAX_CALLS = 8
    character(len=2), parameter :: CRLF = achar(13) // achar(10)

    type :: pair_t
        character(len=:), allocatable :: path, value
    end type pair_t

    type, public :: call_t
        character(len=:), allocatable :: id, name, args
    end type call_t

    type :: brain_t
        character(len=:), allocatable :: endpoint, model, key
        integer :: state = BRAIN_IDLE
        ! the conversation as JSON messages, comma-separated, and the tools
        character(len=:), allocatable :: messages, tools
        ! this round's answer as it streams in, and its tool calls
        character(len=:), allocatable :: answer
        type(call_t) :: calls(MAX_CALLS)
        integer :: n_calls = 0, rounds = 0
        ! what Punchy has done for this request, for the bubble
        character(len=:), allocatable :: done, error
        type(net_stream_t) :: s
    end type brain_t

contains

    subroutine brain_ask(b, question, context)
        !! Starts a request: the system prompt, the document's context and
        !! the question; earlier rounds are forgotten.
        type(brain_t), intent(inout) :: b
        character(*), intent(in) :: question, context
        b%messages = msg("system", "You are Punchy, a cheerful punch card who helps in the word processor " // &
            "fortoffice. Use the tools to read and change the document when asked; changes you make are " // &
            "shown as tracked changes by Punchy. Answer in at most three short sentences, in the language " // &
            "of the question, without markdown.") // "," // &
            msg("user", "The document:" // achar(10) // context // achar(10) // achar(10) // "My request: " // &
            question)
        b%rounds = 0
        b%done = ""
        b%error = ""
        call send(b)
    end subroutine brain_ask

    subroutine brain_cancel(b)
        type(brain_t), intent(inout) :: b
        call net_stream_close(b%s)
        b%state = BRAIN_IDLE
    end subroutine brain_cancel

    subroutine send(b)
        type(brain_t), intent(inout) :: b
        character(len=:), allocatable :: body, headers
        integer :: k
        b%answer = ""
        b%n_calls = 0
        do k = 1, MAX_CALLS
            b%calls(k) = call_t()
        end do
        b%rounds = b%rounds + 1
        body = '{"model":' // jstr(b%model) // ',"stream":true,"max_tokens":1024,' // &
            '"messages":[' // b%messages // '],"tools":' // b%tools // '}'
        headers = ""
        if (len(b%key) > 0) headers = "Authorization: Bearer " // b%key // CRLF
        call net_stream_open(b%s, b%endpoint // "/chat/completions", body=body, headers=headers)
        b%state = BRAIN_BUSY
        if (b%s%status == NET_FAILED .or. b%s%id == 0) then
            b%state = BRAIN_FAILED
            b%error = "cannot reach " // b%endpoint
        end if
    end subroutine send

    integer function brain_poll(b) result(state)
        !! Takes what arrived: words go to `answer`. BRAIN_CALLS when the
        !! round ended with tool calls (b%calls(1:b%n_calls)) for the window
        !! to run, BRAIN_DONE once the model answered in words, BRAIN_FAILED
        !! with `error`.
        type(brain_t), intent(inout) :: b
        character(len=:), allocatable :: data
        state = b%state
        if (b%state /= BRAIN_BUSY) return
        do while (net_stream_next(b%s, data))
            if (trim(data) == "[DONE]") cycle
            call take_chunk(b, data)
        end do
        if (b%s%status == NET_FAILED) then
            b%state = BRAIN_FAILED
            b%error = b%s%message
        else if (b%s%status == NET_DONE .or. b%s%status == NET_CANCELLED) then
            if (b%n_calls == 0) then
                b%state = BRAIN_DONE
            else if (b%rounds >= MAX_ROUNDS) then
                b%state = BRAIN_FAILED
                b%error = "too many steps"
            else
                b%state = BRAIN_CALLS
            end if
        end if
        state = b%state
    end function brain_poll

    subroutine brain_results(b, outs)
        !! The results of this round's tool calls, in order: the calls as the
        !! model's turn, each result, then the next round.
        type(brain_t), intent(inout) :: b
        character(*), intent(in) :: outs(:)
        character(len=:), allocatable :: assistant
        integer :: k
        if (b%state /= BRAIN_CALLS) return
        assistant = '{"role":"assistant","content":' // jstr(b%answer) // ',"tool_calls":['
        do k = 1, b%n_calls
            if (k > 1) assistant = assistant // ","
            assistant = assistant // '{"id":' // jstr(b%calls(k)%id) // &
                ',"type":"function","function":{"name":' // jstr(b%calls(k)%name) // &
                ',"arguments":' // jstr(b%calls(k)%args) // '}}'
        end do
        b%messages = b%messages // "," // assistant // "]}"
        do k = 1, b%n_calls
            b%done = b%done // b%calls(k)%name // " "
            b%messages = b%messages // ',{"role":"tool","tool_call_id":' // jstr(b%calls(k)%id) // &
                ',"content":' // jstr(trim(outs(min(k, size(outs))))) // '}'
        end do
        call send(b)
    end subroutine brain_results

    function json_value(text, path) result(v)
        !! The scalar at `path` of a JSON text, "" when there is none.
        character(*), intent(in) :: text, path
        character(len=:), allocatable :: v
        type(pair_t), allocatable :: pairs(:)
        integer :: k
        v = ""
        call json_pairs(text, pairs)
        do k = 1, size(pairs)
            if (pairs(k)%path == path) then
                v = pairs(k)%value
                return
            end if
        end do
    end function json_value

    subroutine take_chunk(b, data)
        !! One streamed chunk: its words, and pieces of tool calls by their
        !! `index` (the arguments arrive in pieces).
        type(brain_t), intent(inout) :: b
        character(*), intent(in) :: data
        type(pair_t), allocatable :: pairs(:)
        integer :: k, pos, at(MAX_CALLS), slot
        character(len=:), allocatable :: rest
        call json_pairs(data, pairs)
        at = -1
        ! the call each array position stands for
        do k = 1, size(pairs)
            if (starts(pairs(k)%path, "choices.0.delta.tool_calls.") .and. ends(pairs(k)%path, ".index")) then
                pos = position(pairs(k)%path)
                if (pos >= 0 .and. pos < MAX_CALLS) read (pairs(k)%value, *) at(pos + 1)
            end if
        end do
        do k = 1, size(pairs)
            associate (p => pairs(k)%path, v => pairs(k)%value)
                if (p == "choices.0.delta.content") then
                    b%answer = b%answer // v
                else if (starts(p, "choices.0.delta.tool_calls.")) then
                    pos = position(p)
                    if (pos < 0 .or. pos >= MAX_CALLS) cycle
                    slot = at(pos + 1)
                    if (slot < 0) slot = pos
                    slot = slot + 1
                    if (slot > MAX_CALLS) cycle
                    b%n_calls = max(b%n_calls, slot)
                    if (.not. allocated(b%calls(slot)%id)) then
                        b%calls(slot)%id = "call" // achar(48 + slot)
                        b%calls(slot)%name = ""
                        b%calls(slot)%args = ""
                    end if
                    rest = p(index(p(28:), ".") + 28:)
                    select case (rest)
                    case ("id")
                        b%calls(slot)%id = v
                    case ("function.name")
                        b%calls(slot)%name = b%calls(slot)%name // v
                    case ("function.arguments")
                        b%calls(slot)%args = b%calls(slot)%args // v
                    end select
                end if
            end associate
        end do
    contains
        integer function position(path) result(n)
            character(*), intent(in) :: path
            integer :: e, ios
            e = index(path(28:), ".")
            n = -1
            if (e <= 1) return
            read (path(28:26 + e), *, iostat=ios) n
            if (ios /= 0) n = -1
        end function position
    end subroutine take_chunk

    function brain_tools(commands) result(json)
        !! The tools: the window's commands, reading the document, typing at
        !! the caret, finding text.
        character(*), intent(in) :: commands(:)
        character(len=:), allocatable :: json, enum
        integer :: k
        enum = ""
        do k = 1, size(commands)
            if (k > 1) enum = enum // ","
            enum = enum // jstr(trim(commands(k)))
        end do
        json = '[' // tool("run_command", "Run one of the word processor's commands, as its menus and " // &
            "toolbar do, on the selection or at the caret.", &
            '"id":{"type":"string","enum":[' // enum // ']}', '"id"') // "," // &
            tool("read_document", "Read the document: its outline (headings), its whole text, or the " // &
            "selected text.", '"part":{"type":"string","enum":["outline","text","selection"]}', '"part"') // &
            "," // tool("insert_text", "Type text at the caret, replacing the selection. Paragraph breaks " // &
            "as newlines.", '"text":{"type":"string"}', '"text"') // "," // &
            tool("find", "Select the next place where the text occurs.", '"text":{"type":"string"}', '"text"') // &
            "," // tool("add_paragraph", "Add a new paragraph with this text after paragraph number `after` " // &
            "(1 is the first, 0 puts it first, -1 after the last).", '"text":{"type":"string"},' // &
            '"after":{"type":"integer"}', '"text","after"') // &
            "," // tool("go_to", "Put the caret at the document's start or end, or at the start or end of " // &
            "paragraph number `paragraph` (1 is the first).", '"where":{"type":"string","enum":["document_start",' // &
            '"document_end","paragraph_start","paragraph_end"]},"paragraph":{"type":"integer"}', '"where"') // ']'
    contains
        function tool(name, what, props, required) result(t)
            character(*), intent(in) :: name, what, props, required
            character(len=:), allocatable :: t
            t = '{"type":"function","function":{"name":"' // name // '","description":' // &
                jstr(what) // ',"parameters":{"type":"object","properties":{' // props // &
                '},"required":[' // required // ']}}}'
        end function tool
    end function brain_tools

    ! --- JSON ---------------------------------------------------------------------

    subroutine json_pairs(text, pairs)
        !! Every scalar of a JSON text with its path: keys and array
        !! positions (from 0) joined by dots, strings decoded.
        character(*), intent(in) :: text
        type(pair_t), allocatable, intent(out) :: pairs(:)
        type(json_parser_t) :: jp
        type(json_event_t) :: ev
        character(len=64) :: names(64)
        integer :: count(64), depth, n
        logical :: is_array(64)
        allocate (pairs(16))
        n = 0
        depth = 0
        names = ""
        count = 0
        is_array = .false.
        call json_parser_init_strict(jp, text)
        do
            call json_parser_next(jp, ev)
            select case (ev%event_type)
            case (JSON_END_OF_INPUT, JSON_ERROR)
                exit
            case (JSON_KEY)
                if (depth > 0) names(depth) = ev%string_val
            case (JSON_OBJECT_START, JSON_ARRAY_START)
                call element()
                if (depth < size(names)) then
                    depth = depth + 1
                    is_array(depth) = ev%event_type == JSON_ARRAY_START
                    count(depth) = -1
                    names(depth) = ""
                end if
            case (JSON_OBJECT_END, JSON_ARRAY_END)
                depth = max(0, depth - 1)
            case (JSON_STRING)
                call element()
                call add(ev%string_val)
            case (JSON_INTEGER, JSON_REAL)
                call element()
                call add(ev%raw_val)
            case (JSON_BOOL)
                call element()
                call add(trim(merge("true ", "false", ev%bool_val)))
            case (JSON_NULL_VAL)
                call element()
                call add("")
            end select
        end do
        pairs = pairs(1:n)
    contains
        subroutine element()
            ! the next position of an array
            if (depth == 0) return
            if (.not. is_array(depth)) return
            count(depth) = count(depth) + 1
            write (names(depth), '(i0)') count(depth)
        end subroutine element

        subroutine add(value)
            character(*), intent(in) :: value
            type(pair_t), allocatable :: grown(:)
            character(len=:), allocatable :: path
            integer :: k
            path = ""
            do k = 1, depth
                if (k > 1) path = path // "."
                path = path // trim(names(k))
            end do
            if (n == size(pairs)) then
                allocate (grown(2 * n))
                grown(1:n) = pairs(1:n)
                call move_alloc(grown, pairs)
            end if
            n = n + 1
            pairs(n)%path = path
            pairs(n)%value = value
        end subroutine add
    end subroutine json_pairs

    function jstr(t) result(s)
        !! t as a JSON string.
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        s = '"' // json_escape_string(t) // '"'
    end function jstr

    function msg(role, content) result(s)
        character(*), intent(in) :: role, content
        character(len=:), allocatable :: s
        s = '{"role":"' // role // '","content":' // jstr(content) // '}'
    end function msg

    pure logical function starts(t, prefix)
        character(*), intent(in) :: t, prefix
        starts = .false.
        if (len(t) >= len(prefix)) starts = t(1:len(prefix)) == prefix
    end function starts

    pure logical function ends(t, suffix)
        character(*), intent(in) :: t, suffix
        ends = .false.
        if (len(t) >= len(suffix)) ends = t(len(t) - len(suffix) + 1:) == suffix
    end function ends

end module office_punchy_brain
