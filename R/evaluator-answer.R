# The evaluator's answers to the requests that it queues,
# as inst/protocol/README.md gives them.
# Each kind has a function of its own: an evaluation, an output,
# a request, which `request_call()` answers by its type,
# and a `blockr_options` request.

# The reply to a request, from the function of its kind.
# An error that R raises itself, as for a block class that is not registered,
# becomes an `error` that names no phase.
# The reply to an `evaluate` then carries an evaluation's properties.
answer_request <- function(ev, job) {
  tryCatch(
    switch(
      job[["kind"]],
      blockr_options = answer_blockr_options(job),
      evaluate = answer_evaluate(ev, job),
      request = answer_object_request(ev, job),
      output = answer_output(ev, job)
    ),
    error = function(e) job_error_reply(job, e)
  )
}

# The value of each blockr option that R has one for,
# as `blockr_option()` reads it, by name, written as JSON.
# R sends no value for the others, which nothing sets.
# The code on the client that reads a blockr option converts and checks its
# value.
# An error in reading a blockr option or in writing its value fails the
# request, as `blockr_option()` fails where an R option and an environment
# variable disagree.
# It answers for any name, since a client can read whatever the R process can.
answer_blockr_options <- function(job) {

  names <- job[["req"]][["names"]]
  values <- lapply(set_names(nm = names), blockr_option, NULL)
  values <- values[!lgl_ply(values, is.null)]

  list(
    id = job[["id"]],
    status = "ok",
    values = as_json_object(Map(blockr_option_json, names(values), values))
  )
}

# A blockr option's value as JSON, which yyjsonr writes as it writes a
# message, and which `encode_message()` puts in the reply as it is.
# Where yyjsonr cannot write the value, as for a function, the error names
# the blockr option.
blockr_option_json <- function(name, value) {
  tryCatch(
    json_str(value, auto_unbox = TRUE),
    error = function(e) {
      blockr_abort(
        "R cannot write blockr option {name} as JSON: {conditionMessage(e)}",
        class = "blockr_option_unwritable"
      )
    }
  )
}

# Evaluates a block from its recipe, as `evaluate_block()` does,
# with each upstream result at the revision that the recipe names.
# Under the board lock, R first refuses what breaks a lock,
# and where the load lock is on too, it evaluates the block with the class it
# read from the opening board, and a locked block with its opening state and
# the block expression that it built from that state (see
# `lock_evaluation()`).
# R keeps the result under the block's id.
# An evaluation that leaves no result, as one that fails,
# leaves R no result of the block.
answer_evaluate <- function(ev, job) {

  req <- job[["req"]]
  recipe <- req[["recipe"]]
  locked <- lock_evaluation(ev, req)

  lacking <- lacking_results(ev, recipe[["inputs"]])

  if (length(lacking)) {
    return(missing_reply(job[["id"]], lacking))
  }

  entry <- coal(
    locked[["entry"]],
    get_registry_entry(recipe[["registry_id"]], ev$registry),
    fail_all = FALSE
  )
  cls <- entry[["block_class"]]

  bound <- bind_inputs(
    recipe[["inputs"]],
    held_reads(ev, recipe[["inputs"]]),
    class_inputs(cls)
  )

  hold_evaluation(ev, req, bound[["inputs"]])

  ran <- capture_streams(
    eval_block_class(
      cls,
      coal(locked[["state"]], recipe[["state"]], fail_all = FALSE),
      bound[["inputs"]],
      bound[["results"]],
      req[["params"]],
      locked[["built"]]
    )
  )

  res <- ran[["value"]]
  block <- req[["fields"]][["block"]]

  if (identical(res[["status"]], "ok")) {

    assign(
      block,
      list(
        revision = req[["fields"]][["revision"]],
        result = res[["result"]],
        expr = res[["expr"]],
        registry_id = pkg_id(entry[["package"]], entry[["id"]])
      ),
      envir = ev$results
    )

  } else if (exists(block, envir = ev$results, inherits = FALSE)) {

    rm(list = block, envir = ev$results)
  }

  c(
    list(id = job[["id"]], status = res[["status"]]),
    req[["fields"]],
    list(
      summary = res[["summary"]],
      reason = reason_reply(res[["reason"]]),
      conditions = lapply(res[["conditions"]], condition_reply),
      stdout = utf8_text(ran[["stdout"]]),
      stderr = utf8_text(ran[["stderr"]])
    )
  )
}

# Makes a block's output from its result at a revision.
# R calls the output family that the block's class names, as its package
# defines it now, with the board option values, the `info` and the parameters
# that the request carries.
# The output carries the renderer that draws it, that of the family whose
# class the output has, with where R serves the renderer's module, and R keeps
# that renderer with the result, for the renderer's own requests.
# An open family hands its results to the families that the available
# packages list, which the evaluator holds as the app read them.
# R also gets the requests that the output's classes give for it, and keeps
# them with the result, for the requests of its output class.
# So an output fails where its classes give no named list of functions.
# Its reply carries every message and warning raised while R made it,
# as an evaluation's reply does.
# R logs each of them (see `log_reply()`).
answer_output <- function(ev, job) {

  req <- job[["req"]]
  out <- req[["output"]]
  held <- held_result(ev, out[["block"]], out[["revision"]])

  if (is.null(held)) {
    return(missing_reply(job[["id"]], list(out)))
  }

  cls <- get_registry_entry(held[["registry_id"]], ev$registry)[["block_class"]]
  family <- current_family(cls[["output"]])

  made <- run_phase(
    "output",
    {
      res <- family(
        held[["result"]],
        options = req[["options"]],
        info = req[["info"]],
        params = req[["params"]]
      )
      drawn <- drawing_renderer(family, res, ev$families)
      list(
        class = class(res),
        parts = shape_output(res),
        requests = output_class_requests(res),
        drawn = drawn,
        renderer = output_renderer_reply(drawn)
      )
    }
  )

  if (phase_failed(made)) {
    return(error_reply(job[["id"]], made[["conditions"]]))
  }

  held[["output"]] <- made[["value"]][["class"]]
  held[["requests"]] <- made[["value"]][["requests"]]
  held[["renderer"]] <- made[["value"]][["drawn"]]
  assign(out[["block"]], held, envir = ev$results)

  parts <- made[["value"]][["parts"]]

  c(
    list(
      id = job[["id"]],
      status = "ok",
      output = c(
        list(renderer = made[["value"]][["renderer"]]),
        parts[["output"]]
      )
    ),
    if (not_null(parts[["body"]])) list(body = parts[["body"]]),
    list(conditions = lapply(made[["conditions"]], condition_reply))
  )
}

# A request, which R answers through `request_call()`, by the request's class.
# First R checks the results that the request reads, whatever its type,
# and replies `missing` where it lacks one.
# It hands `request_call()` the Shiny session that the evaluator keeps,
# in which R runs a plugin's request.
answer_object_request <- function(ev, job) {

  req <- job[["req"]]
  lacking <- lacking_results(ev, req[["reads"]])

  if (length(lacking)) {
    return(missing_reply(job[["id"]], lacking))
  }

  call <- request_call(
    req,
    held_reads(ev, req[["reads"]]),
    registry = ev$registry,
    options = ev$options,
    plugins = ev$plugins,
    session = ev$session
  )

  answer_call(job[["id"]], call)
}

# Runs a request's function with the arguments that R bound for it,
# inside the Shiny session that the call names, where it names one,
# and replies with its answer.
# The answer is a value, written with every vector as an array, or a reply body.
# The reply carries every message and warning that the function raised.
# R logs each of them (see `log_reply()`).
answer_call <- function(id, call) {

  ran <- run_phase(
    "request",
    {
      res <- with_session(
        call[["session"]],
        do.call(call[["fun"]], call[["args"]], quote = TRUE)
      )
      if (is_reply_body(res)) res else encode_answer(res)
    }
  )

  if (phase_failed(ran)) {
    return(error_reply(id, ran[["conditions"]]))
  }

  c(
    list(id = id, status = "ok"),
    if (is_reply_body(ran[["value"]])) {
      list(body = ran[["value"]])
    } else {
      list(value = ran[["value"]])
    },
    list(conditions = lapply(ran[["conditions"]], condition_reply))
  )
}

# The result that R holds for a block at a revision.
# It is `NULL` where R holds none,
# as when R forgot the block or replaced the result.
held_result <- function(ev, block, revision) {

  held <- get0(block, envir = ev$results, inherits = FALSE)

  if (is.null(held) || !isTRUE(held[["revision"]] == revision)) {
    return(NULL)
  }

  held
}

# The block revisions that R does not hold,
# of those that a recipe's inputs or a request's reads name, each once.
lacking_results <- function(ev, reads) {

  res <- list()

  for (read in reads) {

    if (is.null(read[["block"]]) ||
          not_null(held_result(ev, read[["block"]], read[["revision"]]))) {
      next
    }

    res <- c(
      res,
      list(list(block = read[["block"]], revision = read[["revision"]]))
    )
  }

  unique(res)
}

# The results that R holds of what a recipe's inputs or a request's reads
# name, by block id.
# Each is a list of its `result`, its block expression `expr`, and what R kept
# of the latest output that it made from it: the output's class vector in
# `output`, the requests that its classes give for it in `requests` and the
# renderer that drew it in `renderer`.
# An input named alone is one that R binds itself to the data that `serve()`
# was given, so its entry, named by the input, holds that data as its result.
held_reads <- function(ev, reads) {

  res <- list()

  for (read in reads) {

    block <- read[["block"]]

    if (not_null(block)) {
      held <- ev$results[[block]]
      res[block] <- list(
        list(
          result = held[["result"]],
          expr = held[["expr"]],
          output = held[["output"]],
          requests = held[["requests"]],
          renderer = held[["renderer"]]
        )
      )
      next
    }

    input <- read[["input"]]

    if (!input %in% names(ev$data)) {
      blockr_abort(
        "R binds no data to input {input} itself, so the input names a ",
        "block.",
        class = "evaluator_input_unbound"
      )
    }

    res[input] <- list(list(result = ev$data[[input]]))
  }

  res
}

# The results that a recipe's inputs bind, or a block class request's reads,
# by the data inputs `names` of the block's class,
# from the results that R holds of them, `held`.
# In `inputs`, the upstream ids are named by input,
# as `interpolate()` takes them.
# A variadic block's go under `...` in link order,
# each named by its link's input.
# In `results`, the results are named by id.
# An input named alone is one that R binds itself to the data that `serve()`
# was given, and the block expression names that data by the input.
bind_inputs <- function(reads, held, names) {

  named <- setdiff(names, "...")
  inputs <- list()
  dots <- list()
  results <- list()

  for (read in reads) {

    input <- read[["input"]]
    id <- coal(read[["block"]], input, fail_all = FALSE)

    results[id] <- list(held[[id]][["result"]])

    if (input %in% named) {
      inputs[[input]] <- id
    } else if ("..." %in% names) {
      dots <- c(dots, set_names(list(id), input))
    } else {
      blockr_abort(
        "The block's class has no input {input}.",
        class = "evaluator_input_unknown"
      )
    }
  }

  if (length(dots)) {

    if (!any(nzchar(names(dots)))) {
      names(dots) <- NULL
    }

    inputs[["..."]] <- dots
  }

  list(inputs = inputs, results = results)
}

# The results that a block class's request reads,
# by input, as `run_block_request()` takes them.
input_values <- function(bound) {

  ids <- bound[["inputs"]]
  res <- bound[["results"]]

  values <- lapply(ids[setdiff(names(ids), "...")], function(id) res[[id]])

  if ("..." %in% names(ids)) {
    values[["..."]] <- lapply(ids[["..."]], function(id) res[[id]])
  }

  values
}

missing_reply <- function(id, lacking) {
  list(id = id, status = "missing", missing = lacking)
}

# An `error` with the conditions raised.
# It carries an evaluation's properties where `fields` gives the block and
# revision.
error_reply <- function(id, conditions, fields = NULL) {

  res <- c(
    list(id = id, status = "error"),
    if (not_null(fields)) c(fields, list(summary = NULL, reason = NULL)),
    list(conditions = lapply(conditions, condition_reply))
  )

  if (not_null(fields)) {
    res <- c(res, list(stdout = "", stderr = ""))
  }

  res
}

# A condition that R raised itself, which names no phase.
r_condition <- function(cnd) {
  res <- condition_record(cnd, NULL)
  res[["phase"]] <- NULL
  res
}

# Why a block is invalid or waiting as a reply carries it, as valid UTF-8, or
# `NULL`.
reason_reply <- function(x) {
  if (not_null(x)) utf8_text(x)
}

# A condition as a reply carries it,
# with its class vector as an array and its message as valid UTF-8.
condition_reply <- function(x) {
  c(
    list(severity = x[["severity"]], class = I(x[["class"]])),
    if (not_null(x[["phase"]])) list(phase = x[["phase"]]),
    list(message = utf8_text(x[["message"]]))
  )
}

# The text as one string, its lines joined, made valid UTF-8, which JSON needs.
utf8_text <- function(x) {

  x <- enc2utf8(paste(x, collapse = "\n"))

  if (!validUTF8(x)) {
    x <- iconv(x, "UTF-8", "UTF-8", sub = "?")
  }

  x
}

# Runs `expr` with its standard output and error captured as text,
# and puts back the sinks that were in place.
capture_streams <- function(expr) {

  out_lines <- character()
  err_lines <- character()

  out <- textConnection("out_lines", "w", local = TRUE)
  err <- textConnection("err_lines", "w", local = TRUE)

  sinks <- sink.number()
  messages <- sink.number(type = "message")

  sink(out)
  sink(err, type = "message")

  value <- tryCatch(
    expr,
    finally = {

      while (sink.number() > sinks) {
        sink()
      }

      if (messages == 2L) {
        sink(type = "message")
      } else {
        sink(getConnection(messages), type = "message")
      }

      close(out)
      close(err)
    }
  )

  list(
    value = value,
    stdout = paste(out_lines, collapse = "\n"),
    stderr = paste(err_lines, collapse = "\n")
  )
}
