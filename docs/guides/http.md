# HTTP and HTTPS

The builtin `http` module fetches web pages, calls web APIs, and serves requests. It speaks
HTTP/1.1, over TLS 1.3 for `https://` URLs, and needs nothing installed: like `net`, it is written
in stone, so a built program still depends on no library, and `stone run` and `stone build`
behave alike.

## Making a request

`http.get(url)` sends a `GET` request and gives a `result[http.response, str]`:

```stone
use http

match http.get("https://example.com/"):
    case ok(r):
        print(r.status, r.reason)              // 200 OK
        print(r.header("content-type"))        // some('text/html')
        print(r.text().unwrap().len())
    case err(e):
        print(e)
```

A response has a `status`, a `reason`, its `headers` (a list of `http.header`, each a `name` and
a `value`), and its `body` as `bytes`. `r.header(name)` finds a header whatever its case,
`r.text()` reads the body as UTF-8 text, and `r.ok()` says whether the status is from 200 to 299.

An answer from the server is always `ok`, whatever its status: a `404 Not Found` is a response
like any other, so check `r.status` or `r.ok()`. An `err` means there was no answer to read: the
URL was invalid, the host unknown, the connection refused or cut, the certificate untrusted, or
the response malformed. The module's own errors start with `http: `, such as
`http: invalid URL 'example.com'` (a URL needs its `http://` or `https://`), and those of
connecting are `net`'s and `tls`'s, such as `connection refused: 'localhost:8080'` or
`tls: the certificate is not valid for 'example.com'`.

## Sending data

`http.post(url, body, content_type)` sends a body. With the `json` module, calling a JSON API
takes a few lines:

```stone
use http
use json

fn create(name: str) -> result[int, str]:
    body = json.write(json.value.object({"name": json.value.text(name)}))
    r = http.post("https://api.example.com/items", body.bytes(), "application/json")?
    if not r.ok():
        ret err("the server answered {r.status} {r.reason}")
    created = json.parse(r.text()?)?
    match json.get(created, "id"):
        case some(json.value.integer(id)):
            ret ok(id)
        case _:
            ret err("the answer has no id")

print(create("stone"))
```

For any other method, or to set headers, make an `http.request` and give it to `http.send`.
`http.request.new(method, url)` starts one with no headers or body, and each of its fields can
change before it goes:

```stone
use http

req = http.request.new("PUT", "https://api.example.com/items/7")
req.set_header("Authorization", "Bearer abc123")
req.set_header("Content-Type", "text/plain")
req.body = b"new text"
req.timeout = 5.0
req.redirects = 0
print(http.send(req))
```

The client adds the headers a request lacks: `Host`, `User-Agent: stone`,
`Accept-Encoding: identity` (it does not decompress), `Connection: close`, and `Content-Length`
for a body. `set_header` replaces every header of that name, and `remove_header` drops them.

## Timeouts and redirects

`timeout` is how many seconds connecting, and then each wait for the server, may take before the
request fails with `timed out`: 30 by default, and forever if not above 0.

A response that redirects (`301`, `302`, `303`, `307`, or `308` with a `Location`) is followed,
up to `redirects` times (10 by default), and the response at the end is what the request gives;
one redirect more is the error `http: too many redirects`. With `redirects` at 0, the redirect
itself comes back, to read its `location` header. As browsers do, a `303`, and a `301` or `302`
after a `POST`, turns the request into a `GET` without its body. A redirect to another host
leaves the `Authorization` and `Cookie` headers behind, and one from `https` to `http` is an
error rather than a request sent in the clear.

## HTTPS

An `https://` URL is fetched over TLS 1.3, and the server's certificate must name the host and
lead to a certificate the system trusts, found where the [`tls`
module](../reference/builtins.md#the-tls-module) looks: the files `SSL_CERT_FILE` and
`SSL_CERT_DIR` name, else the system's own (`/etc/ssl/certs/ca-certificates.crt` and its
equivalents, or Windows' certificate store). To trust a development server's certificate, point
`SSL_CERT_FILE` at the certificate of the authority that signed it:

```sh
SSL_CERT_FILE=dev-ca.pem stone run client.stn
```

There is no TLS 1.2, so a server that speaks only that gives
`tls: protocol_version from 'old.example.com'`; most servers speak 1.3.

The cryptography is written in stone too, which makes it slow under `stone run`: checking a
server's certificates there takes a few seconds, and reading runs at a fraction of a megabyte a
second. A built program connects in about a tenth of a second and reads tens of megabytes a
second, so build a program that makes many HTTPS requests.

## Writing a server

`http.listen(host, port)` listens for requests, and the server's `next()` waits for the next one
and gives an `http.exchange`: its `request`, with the `method`, the `url` as the client wrote
it (a path and a query, such as `/hello?name=ada`), the `headers`, and the `body`, and
`respond(response)`, which sends the response and closes the connection. `request.path()` and
`request.query()` split the URL into its path and the pairs of its query.

This program is a small JSON API and a client of it: the server answers a greeting and the sum
of a posted list, and a [task](../tutorial/threads.md) plays the client, since a request waits
for its response and the server must be free to answer it:

```{literalinclude} ../examples/http.stn
:language: stone
```

prints

```{literalinclude} ../examples/http.out
:language: text
```

`http.response.new(status, body)` makes a response with its status's usual reason, and the
server adds the `Date`, `Content-Length`, and `Connection` headers it lacks, and leaves the body
out of the answer to a `HEAD` request. A request the server cannot read, such as one with a
malformed first line or header, gets `400 Bad Request` (or `413`, `431`, `501`, or `505`) without
reaching the program, and a client that connects and sends nothing is dropped; `next()` then
waits for the next request. A client has 30 seconds to send its request, which `srv.timeout`
changes.

A server that answers every request the same way can hand `http.serve` a function instead of
looping itself:

```stone
use http

fn handle(r: http.request) -> http.response:
    ret http.response.new(200, "you asked for {r.path()}\n".bytes())

http.serve("0.0.0.0", 8080, handle).unwrap()
```

`http.serve` returns only if listening fails, so this runs until the program is stopped.

The server handles one request at a time and closes each connection after its response, which
suits tools, tests, and services behind a reverse proxy. It does not speak HTTPS itself: to serve
`https://`, put it behind a proxy such as Caddy or nginx, which handles TLS.

## URLs and queries

`http.parse_url(text)` splits a URL into its `scheme`, `host`, `port` (the scheme's own if none
is written), `path`, and `query`. A query's values are quoted, since characters such as spaces
and `&` would end them: `http.quote(text)` writes every byte but letters, digits, and `-._~` as a
`%` and two hex digits, `http.encode_query(pairs)` makes a whole query, and `http.parse_query`
and `http.unquote` read them back:

```stone
use http

q = http.encode_query([("q", "stone lang"), ("page", "2")])
print(q)                                   // q=stone%20lang&page=2
print(http.parse_query(q))                 // ok([('q', 'stone lang'), ('page', '2')])
print(http.get("https://example.com/search?" + q).is_ok())
```

## Limits

A body comes whole, as `bytes`, and may be at most 64 MiB; there is no streaming of a body as it
arrives. Each request opens a connection of its own. The client does not decompress bodies, keep
cookies, use proxies (`HTTP_PROXY` is ignored), or speak HTTP/2. Every function and type is in
[the reference](../reference/builtins.md#the-http-module).
