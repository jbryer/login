#' JavaScript and CSS dependencies.
#'
#' This ensures the JavaScript and CSS dependencies are available to the
#' client. Files are located in `assets/` folder when installed.
#'
#' @return a list of [htmltools::htmlDependency()] objects defining the
#'   JavaScript and CSS files.
#' @importFrom htmltools htmlDependencies
#' @importFrom utils packageVersion
#' @export
use_login <- function() {
	dependencies <- cookies::cookie_dependency()
	# Use the bundled js-cookie file rather than the CDN href (whose trailing
	# slash breaks dynamic dependency injection inside modal dialogs).
	for(i in seq_along(dependencies)) {
		if(identical(dependencies[[i]]$name, 'js-cookie')) {
			dependencies[[i]]$src$href <- NULL
		}
	}
	dependencies[[length(dependencies) + 1]] <- htmltools::htmlDependency(
		name = 'login-assets',
		version = utils::packageVersion('login'),
		package = 'login',
		src = 'assets',
		script = c('md5.js', 'passwdInputBinding.js'),
		stylesheet = c('style.css')
	)
	return(dependencies)
}
