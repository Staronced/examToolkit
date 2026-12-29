# 独立目录与模拟系统凭据库，不读取真实配置，不接触本机密钥。
library(examToolkit)
profile_fn <- function(name) getFromNamespace(paste0(".qa_", name), "examToolkit")
storage <- tempfile("exam-profiles-")
vault <- new.env(parent = emptyenv())
fake_keys <- list(
  get = function(service) vault[[service]],
  set_with_value = function(service, password) vault[[service]] <- password,
  delete = function(service) rm(list = service, envir = vault)
)
options(examToolkit.profile_dir = storage, examToolkit.key_backend = function() fake_keys)
Sys.unsetenv(c("EXAMTOOLKIT_BASE_URL", "EXAMTOOLKIT_API_KEY", "DEEPSEEK_API_KEY", "OPENAI_API_KEY"))
profile_app <- function(input, output, session) {
  profiles <- profile_fn("profile_server")(input, output, session)
}
path <- profile_fn("profile_file")()
read_profiles <- function() profile_fn("read_profiles")(path)
fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
url <- "https://example.invalid/v1"
other <- "https://other.invalid/v1"

shiny::testServer(profile_app, {
  session$setInputs(profile = "", profile_name = "练习", provider = "custom",
                    base = url, custom_model = "mock", custom_key = "secret-first")
  stopifnot(profiles$config()$key == "secret-first", !file.exists(path), !length(ls(vault)))
  session$setInputs(save_profile = 1)
  first <- read_profiles()$active
  session$setInputs(profile = first, custom_key = "")
  stopifnot(nzchar(first), profiles$config()$key == "secret-first",
            !grepl("secret-", readLines(path)), !grepl("secret-", output$profile_status))
  session$setInputs(base = other)
  stopifnot(fails(profiles$config()))
  session$setInputs(base = url, custom_model = "next", save_profile = 2)
  stopifnot(read_profiles()$items[[first]]$model == "next", profiles$config()$key == "secret-first")
  session$setInputs(profile = "", profile_name = "另一账号", custom_key = "secret-second")
  session$setInputs(save_profile = 3)
  second <- read_profiles()$active
  session$setInputs(profile = second, custom_key = "")
  stopifnot(second != first, length(ls(vault)) == 2L, profiles$config()$key == "secret-second")
  session$setInputs(profile = first, profile_name = "练习")
  stopifnot(read_profiles()$active == first, profiles$config()$key == "secret-first")
  session$setInputs(custom_key = "secret-replacement", save_profile = 4)
  session$setInputs(custom_key = "")
  stopifnot(profiles$config()$key == "secret-replacement", !grepl("secret-", readLines(path)))
})

# 重启时沿用上次选择的账号。凭据库不可用时，可以覆盖为临时密钥。
shiny::testServer(profile_app, {
  first <- read_profiles()$active
  session$setInputs(profile = first, provider = "custom", base = url, custom_model = "next", custom_key = "")
  stopifnot(profiles$config()$key == "secret-replacement")
  options(examToolkit.key_backend = function() stop("mock secret-exception"))
  stopifnot(fails(profiles$config()))
  session$setInputs(custom_key = "secret-temp", save_profile = 1)
  stopifnot(profiles$config()$key == "secret-temp", !grepl("secret-", output$profile_status),
            !grepl("secret-", readLines(path)))
  options(examToolkit.key_backend = function() fake_keys)
  session$setInputs(custom_key = "")
  stopifnot(profiles$config()$key == "secret-replacement")
  session$setInputs(delete_profile = 1)
  stopifnot(length(ls(vault)) == 2L)
  session$setInputs(confirm_delete = 1)
  stopifnot(length(ls(vault)) == 1L, !first %in% names(read_profiles()$items))
})

# 即使手工改写配置文件，凭据库中的地址校验仍能阻止跨地址使用密钥。
db <- read_profiles()
db$items[[db$active]]$base <- other
profile_fn("write_profiles")(path, db)
shiny::testServer(profile_app, {
  session$setInputs(profile = db$active, provider = "custom", base = other, custom_model = "mock", custom_key = "")
  stopifnot(fails(profiles$config()))
  session$setInputs(delete_profile = 1)
  session$setInputs(confirm_delete = 1)
  stopifnot(!length(ls(vault)), !length(read_profiles()$items), read_profiles()$active == "")
  session$setInputs(profile = "", profile_name = "离线", base = "http://127.0.0.1:11434/v1", save_profile = 1)
  stopifnot(!length(ls(vault)), length(read_profiles()$items) == 1L, !nzchar(profiles$config()$key))
})
unlink(storage, recursive = TRUE)
