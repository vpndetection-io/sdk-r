# Address parsing for the bogon check: an address is an integer vector of its bits' bytes, 4 for
# IPv4 and 16 for IPv6, or NULL when the string is no address.

parse_ipv4 <- function(s) {
    if (!grepl("^[0-9]{1,3}(\\.[0-9]{1,3}){3}$", s)) {
        return(NULL)
    }
    parts <- strsplit(s, ".", fixed = TRUE)[[1]]
    # A leading zero is octal to some parsers and decimal to others, so it is no address.
    if (any(nchar(parts) > 1 & startsWith(parts, "0"))) {
        return(NULL)
    }
    octets <- as.integer(parts)
    if (any(octets > 255)) {
        return(NULL)
    }
    octets
}

parse_ipv6 <- function(s) {
    # A zone (`fe80::1%eth0`) names the interface a link-local peer came through and is no part
    # of the address. A "%" with nothing after it is no zone, and a "/" makes the text a prefix:
    # both are left whole, and so are no address.
    s <- sub("%[^/]+$", "", s)
    if (!grepl("^[0-9A-Fa-f:.]+$", s) || lengths(regmatches(s, gregexpr("::", s))) > 1) {
        return(NULL)
    }
    # strsplit() drops what follows a last ":", so a lone one would be read as not there.
    if (grepl("(^|[^:]):$", s)) {
        return(NULL)
    }
    tail_v4 <- NULL
    if (grepl(".", s, fixed = TRUE)) {
        last <- sub("^.*:", "", s)
        tail_v4 <- parse_ipv4(last)
        if (is.null(tail_v4)) {
            return(NULL)
        }
        s <- paste0(substr(s, 1, nchar(s) - nchar(last)), "0:0")
    }
    halves <- strsplit(s, "::", fixed = TRUE)[[1]]
    split_groups <- function(x) {
        if (length(x) == 0 || is.na(x) || x == "") character(0) else strsplit(x, ":", fixed = TRUE)[[1]]
    }
    if (grepl("::", s, fixed = TRUE)) {
        head <- split_groups(halves[1])
        tail <- split_groups(if (length(halves) > 1) halves[2] else "")
        missing <- 8 - length(head) - length(tail)
        if (missing < 1) {
            return(NULL)
        }
        groups <- c(head, rep("0", missing), tail)
    } else {
        groups <- split_groups(s)
    }
    if (length(groups) != 8 || any(!grepl("^[0-9A-Fa-f]{1,4}$", groups))) {
        return(NULL)
    }
    words <- strtoi(groups, 16L)
    bytes <- as.vector(rbind(words %/% 256L, words %% 256L))
    if (!is.null(tail_v4)) {
        bytes[13:16] <- tail_v4
    }
    bytes
}

parse_ip <- function(s) {
    # sub() stops, and grepl() warns, on bytes their encoding cannot read.
    if (!is.character(s) || length(s) != 1 || is.na(s) || !validEnc(s)) {
        return(NULL)
    }
    if (grepl(":", s, fixed = TRUE)) parse_ipv6(s) else parse_ipv4(s)
}

# The cache is keyed by R variable names, which stop at this many bytes.
longest_name <- 10000

# Whether `s` can be sent in a batch and cached: not empty, in bytes jsonlite can write, and no
# longer than a name once in the session's encoding, where latin1 text can double.
can_send <- function(s) {
    !is.na(s) && nzchar(s) && validEnc(s) && Encoding(s) != "bytes" &&
        nchar(enc2native(s), "bytes") <= longest_name
}

# Whether `s` is an address a lookup can send.
is_address <- function(s) {
    can_send(s) && !is.null(parse_ip(s))
}

# Whether 16 bytes are an IPv4-mapped address (::ffff:a.b.c.d).
is_mapped <- function(bytes) {
    length(bytes) == 16 && all(bytes[1:10] == 0) && all(bytes[11:12] == 255)
}

# An IPv4-mapped IPv6 address is the IPv4 visitor a server listening on :: sees, so it is judged,
# sent and cached as that IPv4 address.
unmap_ip <- function(s) {
    bytes <- parse_ip(s)
    if (is_mapped(bytes)) {
        return(paste(bytes[13:16], collapse = "."))
    }
    s
}

# The RFC 5952 text of a 16-byte address: lowercase hex with no leading zeros, and the first of the
# longest runs of two or more zero groups written "::". No tail is written dotted.
ipv6_text <- function(bytes) {
    words <- bytes[seq(1, 15, 2)] * 256L + bytes[seq(2, 16, 2)]
    groups <- sprintf("%x", as.integer(words))
    runs <- rle(words == 0)
    zeros <- ifelse(runs$values, runs$lengths, 0L)
    longest <- which.max(zeros)
    if (zeros[longest] < 2) {
        return(paste(groups, collapse = ":"))
    }
    before <- sum(runs$lengths[seq_len(longest - 1)])
    after <- before + zeros[longest]
    paste0(paste(groups[seq_len(before)], collapse = ":"), "::",
        paste(groups[seq_len(8 - after) + after], collapse = ":"))
}

# The text a lookup caches and sends for `s`: an IPv4-mapped address as the IPv4 address it carries
# and any other IPv6 address in its RFC 5952 text, so every spelling of one address is one request
# and one cache entry. A bogon keeps its own text, which its local answer carries, bar an
# IPv4-mapped one with no zone, and so do a zoned address and what is no address.
carried_ip <- function(s) {
    if (!validEnc(s)) {
        return(s)
    }
    zoned <- grepl("%", s, fixed = TRUE)
    if (zoned && is_bogon(s)) {
        return(s)
    }
    bytes <- parse_ip(s)
    if (length(bytes) != 16) {
        return(s)
    }
    if (is_mapped(bytes)) {
        return(paste(bytes[13:16], collapse = "."))
    }
    if (zoned) {
        return(s)
    }
    canonical <- ipv6_text(bytes)
    # Judged only where the two differ: is_bogon() tries every range.
    if (canonical != s && is_bogon(s)) s else canonical
}

parse_cidr <- function(cidr) {
    parts <- strsplit(cidr, "/", fixed = TRUE)[[1]]
    list(bytes = parse_ip(parts[1]), bits = as.integer(parts[2]))
}

in_cidr <- function(bytes, net) {
    if (length(bytes) != length(net$bytes)) {
        return(FALSE)
    }
    whole <- net$bits %/% 8
    if (whole > 0 && any(bytes[seq_len(whole)] != net$bytes[seq_len(whole)])) {
        return(FALSE)
    }
    rest <- net$bits %% 8
    if (rest == 0) {
        return(TRUE)
    }
    mask <- 256L - 2L^(8L - rest)
    bitwAnd(bytes[whole + 1], mask) == bitwAnd(net$bytes[whole + 1], mask)
}

bogon_nets <- local({
    nets <- NULL
    function() {
        if (is.null(nets)) {
            nets <<- lapply(c(bogon_v4, bogon_v6), parse_cidr)
        }
        nets
    }
})

is_bogon <- function(ip) {
    if (!is.character(ip) || length(ip) != 1 || is.na(ip)) {
        refuse("is_bogon: ip must be one string")
    }
    bytes <- parse_ip(unmap_ip(ip))
    if (is.null(bytes)) {
        return(FALSE)
    }
    for (net in bogon_nets()) {
        if (in_cidr(bytes, net)) {
            return(TRUE)
        }
    }
    FALSE
}
