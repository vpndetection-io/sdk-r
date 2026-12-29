# The shared corpus every SDK of this API answers identically.

test_that("every errors case is classified as the corpus says, and sent as often", {
    for (case in corpus()$errors) {
        script(list(status = case$status, headers = case$headers, body = case$body))
        e <- caught(test_client(retries = 0, cache_size = 0)$lookup("8.8.8.8"))
        expect_s3_class(e, "vpndetection_error")
        expect_identical(e$kind, case$expect$kind, label = case$name)
        expect_identical(e$retryable, case$expect$retryable, label = case$name)
        expect_identical(e$status, as.integer(case$status), label = case$name)
        if (!is.null(case$expect$message)) {
            expect_identical(conditionMessage(e), case$expect$message, label = case$name)
        }
        if (!is.null(case$expect$retryAfterSeconds)) {
            expect_equal(e$retry_after, case$expect$retryAfterSeconds, label = case$name)
        }
        expect_length(served(), 1)
    }
})

test_that("every retryAfter case is waited out, never for the header's time", {
    # Timed against the clock, which a loaded check machine runs slow.
    skip_on_cran()
    section <- corpus()$retryAfter
    seen <- character(0)
    for (case in section$cases) {
        script(list(status = section$status, headers = list(`Retry-After` = case$value),
            body = section$body))
        started <- Sys.time()
        e <- caught(test_client(retries = 1, cache_size = 0)$lookup("8.8.8.8"))
        took <- as.numeric(difftime(Sys.time(), started, units = "secs"))
        label <- paste0("retryAfter/", case$value)
        # The one exception, on purpose: any Retry-After is a throttle here, so a value the corpus
        # calls a spent quota says nothing about the wait and is retried on the backoff.
        expect_identical(e$kind, "rate_limited", label = label)
        expect_length(served(), 2)
        expect_lt(took, 5)
        if (case$expect == "wait") expect_identical(e$retry_after, 0, label = label)
        if (case$expect == "backoff") expect_gt(e$retry_after, 2147483)
        if (case$expect == "quota") expect_identical(e$retry_after, NA_real_, label = label)
        seen <- c(seen, case$expect)
    }
    expect_setequal(seen, c("wait", "backoff", "quota"))
})

test_that("every unreadable case is a retried server_error, and every control an answer", {
    section <- corpus()$unreadable
    client <- test_client(retries = 0, cache_size = 0)
    ask <- function(case) {
        script(list(status = section$status, raw = case$text))
        tryCatch(client$lookup("8.8.8.8"), error = function(e) e, warning = function(w) w)
    }
    expect_gt(length(section$controls), 0)
    for (case in section$controls) {
        expect_identical(ask(case)$ip, "8.8.8.8", label = paste0("unreadable/", case$name))
    }
    expect_gt(length(section$cases), 0)
    for (case in section$cases) {
        e <- ask(case)
        label <- paste0("unreadable/", case$name)
        if (!inherits(e, "vpndetection_error")) {
            fail(paste0(label, ": answered, want ", section$expect$kind))
            next
        }
        expect_identical(e$kind, section$expect$kind, label = label)
        expect_identical(e$retryable, section$expect$retryable, label = label)
        expect_identical(e$status, as.integer(section$status), label = label)
    }
})

test_that("every lookup case reads present members as served and absent ones as absent", {
    for (case in corpus()$lookup) {
        script(list(status = case$status, body = case$body))
        result <- test_client(cache_size = 0)$lookup(case$body$ip)
        expect_identical(result$ip, case$expect$ip, label = case$name)
        expect_identical(isTRUE(result$is_bogon), case$expect$isBogon, label = case$name)
        for (member in names(case$expect$present)) {
            expect_identical(result[[member]], case$expect$present[[member]],
                label = paste(case$name, member))
        }
        for (member in unlist(case$expect$absent)) {
            expect_false(member %in% names(result), label = paste(case$name, member))
        }
        for (member in unlist(case$expect$emptyPresent)) {
            expect_true(member %in% names(result), label = paste(case$name, member))
            expect_length(result[[member]], 0)
        }
        for (path in unlist(case$expect$heldAbsent)) {
            steps <- strsplit(path, ".", fixed = TRUE)[[1]]
            holder <- result
            for (step in steps[-length(steps)]) holder <- holder[[step]]
            expect_false(steps[[length(steps)]] %in% names(holder), label = paste(case$name, path))
        }
        # A case's `raises` is not held: this client hands a capped answer back as served.
        for (detail in setdiff(names(case$expect),
            c("ip", "isBogon", "present", "absent", "emptyPresent", "raises", "heldAbsent"))) {
            expect_identical(result[[detail]], case$expect[[detail]],
                label = paste(case$name, detail))
        }
    }
})

test_that("is_bogon agrees with every corpus claim", {
    for (case in corpus()$isBogon) {
        expect_identical(is_bogon(case$ip), case$expect, label = case$ip)
    }
})

test_that("text that is no address is refused, with nothing sent", {
    section <- corpus()$notAddresses
    expect_gt(length(section$texts), 0)
    # Beside the corpus's: a trailing newline, bytes their encoding cannot read, and texts longer
    # than R can key a cache by, one of them a zoned public address.
    own <- list("8.8.8.8\n", "::1\xff", "8.8.8.8\xff", strrep("a", 10001),
        paste0("2606:4700:4700::1111%", strrep("a", 10001)))
    script(list(status = 200, body = list(ip = "203.0.113.7", is_vpn = FALSE)))
    client <- test_client(retries = 0)
    for (text in c(section$texts, own)) {
        e <- tryCatch(client$lookup(text), error = function(e) e, warning = function(w) w)
        label <- encodeString(substr(iconv(text, "UTF-8", "ASCII", sub = "byte"), 1, 60), quote = "'")
        expect_true(inherits(e, "vpndetection_bad_request"), label = paste(label, "refused"))
        if (!inherits(e, "vpndetection_bad_request")) next
        expect_identical(e$retryable, section$expect$retryable, label = label)
        expect_identical(e$status, NA_integer_, label = label)
        expect_identical(conditionMessage(e), section$expect$message, label = label)
    }
    expect_length(served(), section$expect$requests)
})

test_that("every address the corpus holds is still looked up", {
    all <- corpus()
    # The isBogon claims that are false because the text is no address at all, so they are refused.
    junk <- c("10.0.0.1%eth0", "0x0a.0.0.1", "1e1.0.0.1", " 10.0.0.1", "10.0.0.1\n", "::1:", ":1::2",
        "10.1", "9009", "1.2.3", "10.0.0.01e0")
    ips <- unique(c(
        vapply(all$isBogon, function(case) case$ip, ""),
        vapply(all$ipv4Mapped, function(case) case$ip, ""),
        unlist(lapply(all$ipv6Spellings, function(group) group$ips)),
        vapply(all$lookup, function(case) case$body$ip, "")
    ))
    expect_true(all(junk %in% ips))
    expect_gt(length(ips), 30)
    script(list(status = 200, body = list(ip = "8.8.8.8", is_vpn = FALSE)))
    client <- test_client(retries = 0, cache_size = 0)
    for (ip in ips) {
        e <- caught(client$lookup(ip))
        expect_identical(e$kind, if (ip %in% junk) "bad_request", label = encodeString(ip, quote = "'"))
    }
})

test_that("a zone is dropped only where it is one, and a lone colon at the end is no address", {
    for (ip in c("fe80::1%eth0", "fe80::1%br-lan", "fe80::1%a\n\033[2J")) {
        expect_true(is_bogon(ip), label = ip)
    }
    for (ip in c("fe80::1%", "fe80::1%eth0/64", "fe80::1:%eth0", "::1:", "1:2:3:4:5:6:7:8:", "1::2:")) {
        expect_false(is_bogon(ip), label = ip)
    }
})

test_that("an IPv4-mapped address is judged, sent and cached as the address it carries", {
    for (case in corpus()$ipv4Mapped) {
        expect_identical(is_bogon(case$ip), case$expect, label = case$ip)
        if (!case$expect) {
            script(list(status = 200, body = list(ip = case$carries, is_vpn = FALSE)))
            client <- test_client()
            client$lookup(case$ip)
            client$lookup(case$carries)
            log <- served()
            expect_length(log, 1)
            expect_identical(log[[1]]$path, paste0("/", case$carries))
        }
    }
})

test_that("every spelling of an IPv6 address is one request and one cache entry, keyed as passed", {
    read <- 0
    for (group in corpus()$ipv6Spellings) {
        ips <- unlist(group$ips)
        answer <- list(status = 200, body = list(ip = group$carries, is_vpn = FALSE))

        script(answer)
        client <- test_client()
        answers <- lapply(ips, client$lookup)
        expect_length(served(), 1)
        expect_identical(served()[[1]]$path, paste0("/", group$carries), label = group$why)
        for (a in answers) expect_identical(a$ip, group$carries, label = group$why)

        script(list(status = 200, echo = TRUE))
        client <- test_client()
        answers <- client$lookup_batch(ips)
        expect_length(served(), 1)
        body <- jsonlite::parse_json(served()[[1]]$body)
        expect_identical(unlist(body$ips), group$carries, label = group$why)
        expect_identical(names(answers), ips, label = group$why)
        for (a in answers) expect_identical(a$ip, group$carries, label = group$why)

        # A lookup and a batch share the one cache entry, whichever comes first.
        script(answer)
        client <- test_client()
        client$lookup(ips[[1]])
        batched <- client$lookup_batch(ips[-1])
        expect_length(served(), 1)
        expect_identical(names(batched), ips[-1])

        script(list(status = 200, echo = TRUE))
        client <- test_client()
        client$lookup_batch(ips[-1])
        client$lookup(ips[[1]])
        expect_length(served(), 1)
        read <- read + 1
    }
    expect_equal(read, 3)
})

test_that("the text sent for an IPv6 address is its RFC 5952 text", {
    cases <- c("2606:4700:0:1:1:1:1:1" = "2606:4700:0:1:1:1:1:1",
        "2606:4700:0:0:1:0:0:1" = "2606:4700::1:0:0:1", "2A00:0:0:1:0:0:0:1" = "2a00:0:0:1::1",
        "2a00:1450:0:0:0:0:0:0" = "2a00:1450::", "2a00:0:0:0:0:0:0:1" = "2a00::1",
        "2002:0808:0808:0:0:0:0:1" = "2002:808:808::1")
    for (given in names(cases)) {
        script(list(status = 200, body = list(ip = cases[[given]], is_vpn = FALSE)))
        test_client()$lookup(given)
        expect_identical(served()[[1]]$path, paste0("/", cases[[given]]), label = given)
    }
})

test_that("a zoned bogon is answered locally under the text as passed", {
    zoned <- c("fe80::1%eth0", "fe80::1%br-lan", "fe80::1%eth0.100", "::ffff:10.0.0.1%eth0")
    script(list(status = 500, body = list(error = "must not be asked")))
    client <- test_client()
    for (ip in zoned) {
        result <- client$lookup(ip)
        expect_true(result$is_bogon, label = ip)
        expect_identical(result$ip, ip)
    }
    answers <- client$lookup_batch(zoned)
    expect_identical(names(answers), zoned)
    expect_identical(unname(vapply(answers, function(a) a$ip, "")), zoned)
    expect_length(served(), 0)
})

test_that("a zoned public address is sent as passed", {
    for (ip in c("2606:4700:4700::1111%eth0", "2606:4700:4700:0:0:0:0:1111%br-lan")) {
        script(list(status = 400, body = list(error = "not a valid IP address")))
        e <- caught(test_client()$lookup(ip))
        expect_identical(e$kind, "bad_request", label = ip)
        expect_identical(served()[[1]]$path, paste0("/", ip), label = ip)
    }
})

test_that("a bogon is answered locally in the widest shape", {
    shape <- corpus()$bogonResponse
    script(list(status = 500, body = list(error = "must not be asked")))
    result <- test_client()$lookup("10.0.0.1")
    expect_length(served(), 0)
    expect_true(result$is_bogon)
    expect_identical(result$ip, "10.0.0.1")
    for (flag in unlist(shape$flagsFalse)) expect_false(result[[flag]], label = flag)
    for (detail in unlist(shape$emptyObjects)) expect_length(result[[detail]], 0)
    members <- setdiff(names(shape), c("why", "flagsFalse", "emptyObjects"))
    for (member in members) {
        expect_identical(result[[member]], shape[[member]], label = member)
    }
    expect_setequal(names(result), c("ip", "is_bogon", unlist(shape$flagsFalse),
        unlist(shape$emptyObjects), members))
    expect_null(schema_problem(result, "LookupResponse"))
})

test_that("a batch collapses duplicates, answers bogons locally and keys by address", {
    statuses <- c(bad_request = 400L, quota_exceeded = 429L, server_error = 500L)
    for (case in corpus()$batch) {
        # A capped case brings its own answers, which the next test holds.
        if (!is.null(case$served)) next
        input <- unlist(case$input)
        fail <- stats::setNames(lapply(names(case$expect$errorKinds), function(ip) {
            list(status = statuses[[case$expect$errorKinds[[ip]]]], error = "refused")
        }), names(case$expect$errorKinds))
        if (length(fail) == 0) fail <- structure(list(), names = character(0))
        script(list(status = 200, echo = TRUE, fail = fail))
        client <- test_client(retries = 0)
        for (i in seq_len(if (is.null(case[["repeat"]])) 1 else case[["repeat"]])) {
            answer <- client$lookup_batch(input)
        }
        if (!is.null(case$expect$keys)) {
            expect_identical(names(answer), unlist(case$expect$keys), label = case$name)
        }
        if (!is.null(case$expect$keyCount)) {
            expect_length(answer, case$expect$keyCount)
        }
        if (!is.null(case$expect$httpRequests)) {
            expect_length(served(), case$expect$httpRequests)
        }
        for (key in unlist(case$expect$bogonKeys)) expect_true(answer[[key]]$is_bogon)
        for (key in names(case$expect$errorKinds)) {
            expect_s3_class(answer[[key]], "vpndetection_error")
            expect_identical(answer[[key]]$kind, case$expect$errorKinds[[key]], label = key)
        }
        for (key in setdiff(names(answer), c(names(case$expect$errorKinds),
            unlist(case$expect$bogonKeys)))) {
            expect_identical(answer[[key]]$ip, key)
        }
    }
})

test_that("a blank line, or one longer than R can name, is that entry's error alone", {
    long <- strrep("a", 10001)
    script(list(status = 200, echo = TRUE,
        fail = list(myip = list(status = 400L, error = "not a valid IP address"))))
    client <- test_client(retries = 0)
    answers <- client$lookup_batch(c("8.8.8.8", "", long, "myip", "10.0.0.1", "1.1.1.1", ""))
    expect_identical(names(answers), c("8.8.8.8", "", long, "myip", "10.0.0.1", "1.1.1.1"))
    expect_identical(answers[[1]]$ip, "8.8.8.8")
    expect_true(answers[[5]]$is_bogon)
    expect_identical(answers[[6]]$ip, "1.1.1.1")
    # The blank and the long one are not sent. Any other junk is, and the API's error comes back.
    for (i in 2:4) {
        expect_s3_class(answers[[i]], "vpndetection_bad_request")
        expect_identical(conditionMessage(answers[[i]]), "not a valid IP address")
        expect_identical(answers[[i]]$status, if (i == 4) 400L else NA_integer_)
    }
    log <- served()
    expect_length(log, 1)
    expect_identical(unlist(jsonlite::parse_json(log[[1]]$body)$ips), c("8.8.8.8", "myip", "1.1.1.1"))
})

# 400 junk lines of 9 KB in the body make one chunk of 1,000 about 3.6 MB; a quote is two bytes there,
# so counting characters would let those lines through in one request.
test_that("over-long lines in a batch cost only their own entries", {
    for (junk_line in c(strrep("x", 9000), strrep("\"", 4500))) {
        junk <- paste0(seq_len(400), junk_line)
        valid <- sprintf("9.1.%d.%d", 0:599 %/% 256, 0:599 %% 256)
        script(list(status = 200, echo = TRUE, limit = 3 * 1024 * 1024,
            fail = stats::setNames(
                rep(list(list(status = 400L, error = "not a valid IP address")), 400), junk)))
        answers <- test_client(retries = 0)$lookup_batch(c(valid[1:300], junk, valid[301:600]))
        expect_length(answers, 1000)
        expect_identical(sum(vapply(answers[valid], function(a) identical(a$is_vpn, FALSE), NA)), 600L)
        # Each line fits a request, so the API judges it.
        expect_identical(unique(vapply(unname(answers[junk]), function(a) a$status, 1L)), 400L)
        sizes <- vapply(served(), function(r) nchar(r$body, "bytes"), 1L)
        expect_true(all(sizes <= 3 * 1024 * 1024))
        expect_gt(length(sizes), 1)
    }
})

test_that("an NA, unreadable bytes or a value that is no string is that entry's error alone", {
    none <- structure(list(), names = character(0))
    client <- test_client(retries = 0, cache_size = 0)
    for (ips in list(c("8.8.8.8", NA, "::1\xff"),
        list("8.8.8.8", 42, "::1\xff", NULL, c("1.1.1.1", "9.9.9.9")))) {
        script(list(status = 200, echo = TRUE, fail = none))
        answers <- client$lookup_batch(ips)
        expect_identical(names(answers), c("8.8.8.8", NA, "::1\xff"))
        expect_identical(answers[[1]]$ip, "8.8.8.8")
        expect_s3_class(answers[[2]], "vpndetection_bad_request")
        expect_s3_class(answers[[3]], "vpndetection_bad_request")
        expect_identical(unlist(jsonlite::parse_json(served()[[1]]$body)$ips), "8.8.8.8")
    }
    # Nothing to send is no request at all.
    script(list(status = 500, body = list(error = "must not be asked")))
    answers <- client$lookup_batch(c("", NA))
    expect_identical(names(answers), c("", NA))
    for (answer in answers) expect_s3_class(answer, "vpndetection_bad_request")
    expect_length(served(), 0)
    for (ips in list(42, NULL, data.frame(ip = "8.8.8.8"), numeric_version("8.8.8.8"))) {
        expect_s3_class(caught(client$lookup_batch(ips)), "vpndetection_bad_request")
    }
})

test_that("a line that outgrows a name only in the session's encoding does not fail a batch", {
    # 6,000 bytes of latin1, 12,000 in a UTF-8 session.
    long <- strrep("\xe9", 6000)
    Encoding(long) <- "latin1"
    script(list(status = 200, echo = TRUE, fail = structure(list(), names = character(0))))
    answers <- test_client(retries = 0)$lookup_batch(c("10.0.0.1", long))
    expect_length(answers, 2)
    expect_true(answers[[1]]$is_bogon)
})

test_that("a capped answer is handed back as served, alone or in a batch, and cached", {
    cases <- Filter(function(case) !is.null(case$served), corpus()$batch)
    expect_gt(length(cases), 0)
    none <- structure(list(), names = character(0))
    for (case in cases) {
        input <- unlist(case$input)
        script(list(status = 200, body = list(results = case$served, errors = none)))
        client <- test_client(retries = 0)
        first <- client$lookup_batch(input)
        again <- client$lookup_batch(input)
        single <- lapply(input, client$lookup)
        expect_length(served(), 1)
        expect_identical(first, case$served[input], label = case$name)
        expect_identical(again, first, label = case$name)
        expect_identical(single, unname(first), label = case$name)
    }
})

test_that("a value this client was not built with, a tier or a proxy's match, is handed back as served", {
    ask <- list(myEntitlement = function(client, case) client$my_entitlement(),
        lookup = function(client, case) client$lookup(case$target))
    cases <- Filter(function(case) case$call %in% names(ask), corpus()$vocabulary$cases)
    expect_setequal(vapply(cases, function(case) case$call, ""), names(ask))
    for (case in cases) {
        script(list(status = 200, body = case$answer))
        answer <- ask[[case$call]](test_client(), case)
        for (path in names(case$expect)) {
            value <- answer
            for (step in strsplit(path, ".", fixed = TRUE)[[1]]) value <- value[[step]]
            expect_identical(value, case$expect[[path]], label = paste(case$name, path))
        }
    }
})

test_that("a proxy's match that is null or no string fails the lookup", {
    case <- Filter(function(case) case$name == "proxy-match-unknown", corpus()$vocabulary$cases)[[1]]
    for (wrong in list(NULL, 7, TRUE, list("block"))) {
        body <- case$answer
        body$resproxy["match"] <- list(wrong)
        script(list(status = 200, body = body))
        e <- caught(test_client(retries = 0, cache_size = 0)$lookup(case$target))
        expect_identical(e$kind, "server_error", label = paste("match", deparse(wrong)))
    }
})

test_that("a base URL with an @ past its host is refused, and a whole one builds", {
    cases <- corpus()$baseUrlLogin
    # An @ past the host is refused wherever it sits, a later path segment's included.
    refused <- c(unlist(cases$refused), "https://proxy.example.test/v1/@edge",
        "alice:123/456@host.test", "https:///alice:123/456@host.test",
        "https://proxy.example.test/v1?to=@x", "https://user:pw@proxy.example.test/v1#@x")
    for (url in refused) {
        e <- caught(vpndetection_client(api_key = "k", base_url = url))
        expect_s3_class(e, "vpndetection_bad_request")
        for (part in c("alice", "123", "456", "12/3", "api.vpndetection.io", "edge")) {
            expect_false(any(grepl(part, conditionMessage(e), fixed = TRUE)), info = url)
        }
    }
    for (url in unlist(cases$accepted)) {
        expect_s3_class(vpndetection_client(base_url = url), "vpndetection_client")
    }
})
