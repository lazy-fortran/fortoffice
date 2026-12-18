program office_web
    !! fortoffice in a browser: the window's frame procedure on FortUI's web
    !! host, with the document the page preloads into the virtual file system.
    use fortui, only: ui_init, ui_run
    use fortui_web, only: web_backend_t
    use office_app, only: app_setup, app_open, app_frame
    implicit none
    integer :: stat
    call ui_init(web_backend_t(root_id="app"), 1000, 800, "fortoffice", stat=stat)
    if (stat /= 0) error stop "no browser document"
    call app_setup()
    call app_open("/documents/Welcome.docx")
    call ui_run(app_frame)
end program office_web
