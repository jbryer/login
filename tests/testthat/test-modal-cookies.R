new_cookie_mock_session <- function(http_cookie = "") {
	sess <- shiny::MockShinySession$new()
	class(sess) <- c("ShinySession", class(sess))
	unlockBinding("request", sess)
	rm("request", envir = sess)
	sess$request <- list(HTTP_COOKIE = http_cookie)
	sess
}

test_that("use_login includes local cookie dependencies for modal dialogs", {
	deps <- use_login()
	dep_names <- vapply(deps, function(d) d$name, character(1))
	expect_true("js-cookie" %in% dep_names)
	expect_true("cookie_input" %in% dep_names)
	expect_true("login-assets" %in% dep_names)

	js_cookie_dep <- deps[[which(dep_names == "js-cookie")]]
	expect_null(js_cookie_dep$src$href)
	expect_equal(js_cookie_dep$src$file, "js")

	page_deps <- htmltools::findDependencies(shiny::fluidPage(use_login()))
	page_dep_names <- vapply(page_deps, function(d) d$name, character(1))
	expect_true(all(c("js-cookie", "cookie_input", "login-assets") %in% page_dep_names))
})

test_that("UI helpers attach flat dependencies without CDN js-cookie href", {
	for(ui_fn in list(login_ui, new_user_ui, reset_password_ui)) {
		ui_deps <- htmltools::findDependencies(ui_fn("modal_test"))
		ui_dep_names <- vapply(ui_deps, function(d) d$name, character(1))
		expect_true(all(c("js-cookie", "cookie_input", "login-assets") %in% ui_dep_names))
		js_cookie_dep <- ui_deps[[which(ui_dep_names == "js-cookie")]]
		expect_null(js_cookie_dep$src$href)
	}
})

test_that("login_server handles cookie_name = NULL with non-empty HTTP_COOKIE", {
	skip_if_not_installed("RSQLite")
	conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
	on.exit(DBI::dbDisconnect(conn), add = TRUE)

	sess <- new_cookie_mock_session(http_cookie = "other_cookie=1")
	msgs <- capture.output(
		shiny::testServer(
			login_server,
			args = list(id = "null_cookie", db_conn = conn, cookie_name = NULL),
			session = sess,
			expr = {
				session$flushReact()
				expect_false(session$returned$logged_in)
			}
		),
		type = "message"
	)
	expect_false(any(grepl("Warning: Error", msgs, fixed = TRUE)))
})

test_that("login_server removes corrupted encrypted cookies without logging in", {
	skip_if_not_installed("RSQLite")
	conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
	on.exit(DBI::dbDisconnect(conn), add = TRUE)

	sess <- new_cookie_mock_session(http_cookie = "loginusername=notvalidhex")
	sent <- list()
	unlockBinding("sendCustomMessage", sess)
	rm("sendCustomMessage", envir = sess)
	sess$sendCustomMessage <- function(type, message) {
		sent[[length(sent) + 1]] <<- list(type = type, message = message)
	}

	expect_warning(
		shiny::testServer(
			login_server,
			args = list(
				id = "bad_cookie",
				db_conn = conn,
				cookie_name = "loginusername",
				cookie_password = "testcookiepassword"
			),
			session = sess,
			expr = {
				session$flushReact()
				expect_false(session$returned$logged_in)
			}
		),
		"Error retrieving cookie value."
	)
	expect_length(sent, 1)
	expect_equal(sent[[1]]$type, "cookie-remove")
	expect_equal(sent[[1]]$message$name, "loginusername")
})

test_that("cookies work end-to-end when login_ui is inside a modal dialog", {
	skip_on_cran()
	skip_if_not_installed("chromote")
	skip_if_not_installed("callr")
	skip_if_not_installed("httpuv")
	skip_if_not_installed("RSQLite")

	chrome_path <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
	skip_if(is.null(chrome_path) || !nzchar(chrome_path), "Chrome/Edge binary not found")

	pkg_path <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = FALSE)
	use_load_all <- file.exists(file.path(pkg_path, "DESCRIPTION"))
	if(use_load_all) {
		skip_if_not_installed("pkgload")
	}

	run_modal_cookie_check <- function(include_use_login) {
		port <- httpuv::randomPort()
		db_file <- tempfile(fileext = ".sqlite")
		on.exit(unlink(db_file), add = TRUE)

		app_proc <- callr::r_bg(function(db_file, lib_paths, include_use_login, port, pkg_path, use_load_all) {
			.libPaths(lib_paths)
			library(shiny)
			if(use_load_all && requireNamespace("pkgload", quietly = TRUE)) {
				pkgload::load_all(pkg_path, quiet = TRUE)
			} else {
				library(login)
			}
			APP_ID <- "login_modal"
			conn <- DBI::dbConnect(RSQLite::SQLite(), db_file)
			DBI::dbWriteTable(conn, "users", data.frame(
				username = "test@example.com",
				password = digest::digest(
					paste0("login_demo", digest::digest("test", algo = "md5", serialize = FALSE)),
					algo = "sha512",
					serialize = FALSE
				),
				created_date = as.numeric(Sys.time()),
				stringsAsFactors = FALSE
			))
			ui <- fluidPage(
				if(include_use_login) use_login(),
				uiOutput("login_button"),
				textOutput("is_logged_in")
			)
			server <- function(input, output, session) {
				USER <- login_server(
					id = APP_ID,
					db_conn = conn,
					cookie_name = "loginusername",
					cookie_password = "testcookiepassword",
					salt = "login_demo"
				)
				output$login_button <- renderUI({
					if(USER$logged_in) {
						logout_button(APP_ID, check_login = FALSE)
					} else {
						actionButton("login_button", "Login")
					}
				})
				observeEvent(input$login_button, {
					showModal(modalDialog(login_ui(id = APP_ID)))
				})
				observe({
					if(USER$logged_in) removeModal()
				})
				output$is_logged_in <- renderText({ USER$logged_in })
			}
			shiny::runApp(shinyApp(ui = ui, server = server), port = port, launch.browser = FALSE)
		}, args = list(
			db_file = db_file,
			lib_paths = .libPaths(),
			include_use_login = include_use_login,
			port = port,
			pkg_path = pkg_path,
			use_load_all = use_load_all
		), stdout = "|", stderr = "|")
		on.exit(app_proc$kill(), add = TRUE)

		url <- paste0("http://127.0.0.1:", port)
		b <- chromote::ChromoteSession$new()
		on.exit(b$close(), add = TRUE)

		# Wait for server to listen
		connected <- FALSE
		for(i in 1:40) {
			if(!app_proc$is_alive()) {
				stop("Shiny worker exited early: ", paste(app_proc$read_error_lines(), collapse = "\n"))
			}
			Sys.sleep(0.25)
			ok <- tryCatch({ b$Page$navigate(url); TRUE }, error = function(e) FALSE)
			if(ok) {
				connected <- TRUE
				break
			}
		}
		expect_true(connected)
		for(i in 1:30) {
			if(!app_proc$is_alive()) {
				stop("Shiny worker exited early: ", paste(app_proc$read_error_lines(), collapse = "\n"))
			}
			Sys.sleep(0.2)
			if(isTRUE(b$Runtime$evaluate("!!document.querySelector('button#login_button')")$result$value)) break
		}

		b$Runtime$evaluate("document.querySelector('button#login_button').click()")
		for(i in 1:30) {
			Sys.sleep(0.2)
			if(isTRUE(b$Runtime$evaluate("!!document.getElementById('login_modal-username')")$result$value)) break
		}
		Sys.sleep(0.3)
		expect_equal(b$Runtime$evaluate("typeof Cookies")$result$value, "object")

		b$Runtime$evaluate("
			$('#login_modal-username').val('test@example.com').trigger('change');
			$('#login_modal-password').val('test').trigger('change');
		")
		Sys.sleep(0.4)
		b$Runtime$evaluate("document.getElementById('login_modal-Login').click()")

		for(i in 1:30) {
			Sys.sleep(0.2)
			if(identical(b$Runtime$evaluate("document.getElementById('is_logged_in')?.innerText")$result$value, "TRUE")) break
		}
		expect_equal(b$Runtime$evaluate("document.getElementById('is_logged_in')?.innerText")$result$value, "TRUE")
		Sys.sleep(0.5)
		expect_match(b$Runtime$evaluate("document.cookie")$result$value, "loginusername=")

		# Reload and verify auto-login via cookie
		b$Page$reload()
		for(i in 1:30) {
			Sys.sleep(0.2)
			if(identical(b$Runtime$evaluate("document.getElementById('is_logged_in')?.innerText")$result$value, "TRUE")) break
		}
		expect_equal(b$Runtime$evaluate("document.getElementById('is_logged_in')?.innerText")$result$value, "TRUE")

		# Logout clears cookie
		for(i in 1:20) {
			Sys.sleep(0.2)
			if(isTRUE(b$Runtime$evaluate("!!document.getElementById('login_modal-logout')")$result$value)) break
		}
		b$Runtime$evaluate("document.getElementById('login_modal-logout').click()")
		for(i in 1:20) {
			Sys.sleep(0.2)
			if(identical(b$Runtime$evaluate("document.getElementById('is_logged_in')?.innerText")$result$value, "FALSE")) break
		}
		Sys.sleep(0.5)
		expect_false(grepl("loginusername=", b$Runtime$evaluate("document.cookie")$result$value))

		stderr_lines <- app_proc$read_error_lines()
		expect_false(any(grepl("Error in rlang::abort", stderr_lines, fixed = TRUE)))
	}

	run_modal_cookie_check(include_use_login = TRUE)
	run_modal_cookie_check(include_use_login = FALSE)
})
