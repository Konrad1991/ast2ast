# The Memory Model: Copy, Borrow, Ref

When does **ast2ast** duplicate your data, and when do writes inside a
function stay visible to the caller? It depends on which boundary the
argument crosses – and the same keyword can mean different things on
each.

Base R never faces this question: vectors and lists are copy-on-modify,
so a change a function makes to its argument never escapes. The one
keyword that changes that – `ref` – has no counterpart in ordinary R, so
it is worth being precise about where it applies.

## Boundary 1 – R calls the translated function

The argument arrives as a `SEXP` (an ordinary R object) and is turned
into an `etr` vector before the body runs.

default
![](data:image/svg+xml;base64,PHN2ZyBjbGFzcz0iZGlhZ3JhbSIgdmlld2JveD0iMCAwIDI2MCAyNzAiIHJvbGU9ImltZyIgYXJpYS1sYWJlbD0iUiBjYWxscyB0aGUgdHJhbnNsYXRlZCBmdW5jdGlvbjsgdGhlIFNFWFAgY29udGVudHMgYXJlIGNvcGllZCBpbnRvIHRoZSBmdW5jdGlvbiYjMzk7cyBvd24gdmVjdG9yIGF0IGEgbmV3IGFkZHJlc3MsIHNvIHRoZSBjYWxsZXImIzM5O3MgUiB2ZWN0b3IgaXMgdW5jaGFuZ2VkIGFmdGVyIHRoZSBjYWxsLiI+PHJlY3QgY2xhc3M9InN1cmYgcnVsZS1zdHJva2UiIHg9Ijg4IiB5PSI4IiB3aWR0aD0iODQiIGhlaWdodD0iMzIiIHJ4PSI1IiBzdHJva2Utd2lkdGg9IjEuMiIgLz48dGV4dCBjbGFzcz0idmFsIiB4PSIxMzAiIHk9IjI0IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj52ZWM8L3RleHQ+PHRleHQgY2xhc3M9InN1YiIgeD0iMTMwIiB5PSIzNSIgdGV4dC1hbmNob3I9Im1pZGRsZSI+aW4gUjwvdGV4dD48bGluZSB4MT0iMTMwIiB5MT0iNDIiIHgyPSIxMzAiIHkyPSI1OSIgc3Ryb2tlPSJjdXJyZW50Q29sb3IiIHN0cm9rZS13aWR0aD0iMS40Ij48L2xpbmU+PHBvbHlnb24gcG9pbnRzPSIxMzAsNjIgMTI2LDU0IDEzNCw1NCIgZmlsbD0iY3VycmVudENvbG9yIj48L3BvbHlnb24+PHRleHQgY2xhc3M9ImNhcCIgeD0iMTM4IiB5PSI1NCIgdGV4dC1hbmNob3I9InN0YXJ0Ij5ob2xkczwvdGV4dD48cmVjdCBjbGFzcz0ic3VyZiBydWxlLXN0cm9rZSIgeD0iMjQiIHk9IjY0IiB3aWR0aD0iMjEyIiBoZWlnaHQ9IjQyIiByeD0iNSIgc3Ryb2tlLXdpZHRoPSIxLjIiIC8+PHRleHQgY2xhc3M9InZhbCBtb25vIiB4PSIxMzAiIHk9Ijg0IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5bOSwgNSwKNl08L3RleHQ+PHRleHQgY2xhc3M9InN1YiBtb25vIiB4PSIxMzAiIHk9Ijk3IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5TRVhQIGRhdGEgwrcKMHjigKZkMmIwPC90ZXh0PjxsaW5lIHgxPSIxMzAiIHkxPSIxMDgiIHgyPSIxMzAiIHkyPSIxNTAiIHN0cm9rZT0iY3VycmVudENvbG9yIiBzdHJva2Utd2lkdGg9IjEuNCIgc3Ryb2tlLWRhc2hhcnJheT0iNCAzIj48L2xpbmU+PHBvbHlnb24gcG9pbnRzPSIxMzAsMTUzIDEyNiwxNDUgMTM0LDE0NSIgZmlsbD0iY3VycmVudENvbG9yIj48L3BvbHlnb24+PHRleHQgY2xhc3M9ImNhcCIgeD0iMTQwIiB5PSIxMzMiIHRleHQtYW5jaG9yPSJzdGFydCI+Y29weSBvbgpjYWxsPC90ZXh0PjxyZWN0IGNsYXNzPSJzdXJmIHJ1bGUtc3Ryb2tlIiB4PSIyNCIgeT0iMTU1IiB3aWR0aD0iMjEyIiBoZWlnaHQ9IjQyIiByeD0iNSIgc3Ryb2tlLXdpZHRoPSIxLjIiIC8+PHRleHQgY2xhc3M9InZhbCBtb25vIiB4PSIxMzAiIHk9IjE3NSIgdGV4dC1hbmNob3I9Im1pZGRsZSI+WzksIDUsCjZdPC90ZXh0Pjx0ZXh0IGNsYXNzPSJzdWIgbW9ubyIgeD0iMTMwIiB5PSIxODgiIHRleHQtYW5jaG9yPSJtaWRkbGUiPmZyZXNoIGNvcHkgwrcKMHjigKYyMmIwPC90ZXh0PjxsaW5lIHgxPSIxMzAiIHkxPSIyMzgiIHgyPSIxMzAiIHkyPSIyMDIiIHN0cm9rZT0iY3VycmVudENvbG9yIiBzdHJva2Utd2lkdGg9IjEuNCI+PC9saW5lPjxwb2x5Z29uIHBvaW50cz0iMTMwLDE5OSAxMjYsMjA3IDEzNCwyMDciIGZpbGw9ImN1cnJlbnRDb2xvciI+PC9wb2x5Z29uPjx0ZXh0IGNsYXNzPSJjYXAiIHg9IjEzOCIgeT0iMjIzIiB0ZXh0LWFuY2hvcj0ic3RhcnQiPmhvbGRzPC90ZXh0PjxyZWN0IGNsYXNzPSJzdXJmIHJ1bGUtc3Ryb2tlIiB4PSI4OCIgeT0iMjM4IiB3aWR0aD0iODQiIGhlaWdodD0iMzIiIHJ4PSI1IiBzdHJva2Utd2lkdGg9IjEuMiIgLz48dGV4dCBjbGFzcz0idmFsIiB4PSIxMzAiIHk9IjI1NCIgdGV4dC1hbmNob3I9Im1pZGRsZSI+eDwvdGV4dD48dGV4dCBjbGFzcz0ic3ViIiB4PSIxMzAiIHk9IjI2NSIgdGV4dC1hbmNob3I9Im1pZGRsZSI+aW4gZjwvdGV4dD48L3N2Zz4=)

**Copied.** The `SEXP` contents land in `f`’s own vector at a new
address. Your R vector is unchanged after the call.

borrow_vec(double)
![](data:image/svg+xml;base64,PHN2ZyBjbGFzcz0iZGlhZ3JhbSIgdmlld2JveD0iMCAwIDI2MCAyNzAiIHJvbGU9ImltZyIgYXJpYS1sYWJlbD0iV2l0aCBib3Jyb3dfdmVjLCB0aGUgZnVuY3Rpb24mIzM5O3MgdmVjdG9yIGFuZCB0aGUgY2FsbGVyJiMzOTtzIFIgdmVjdG9yIGJvdGggcG9pbnQgdG8gb25lIGJ1ZmZlciBhdCB0aGUgc2FtZSBhZGRyZXNzOyBubyBkYXRhIGlzIGNvcGllZCwgYW5kIHdpdGhvdXQgY29uc3QgYSB3cml0ZSByZWFjaGVzIHRoZSBjYWxsZXImIzM5O3Mgc3RvcmFnZS4iPjxyZWN0IGNsYXNzPSJzdXJmIHJ1bGUtc3Ryb2tlIiB4PSI4OCIgeT0iMTQiIHdpZHRoPSI4NCIgaGVpZ2h0PSIzMiIgcng9IjUiIHN0cm9rZS13aWR0aD0iMS4yIiAvPjx0ZXh0IGNsYXNzPSJ2YWwiIHg9IjEzMCIgeT0iMzAiIHRleHQtYW5jaG9yPSJtaWRkbGUiPnZlYzwvdGV4dD48dGV4dCBjbGFzcz0ic3ViIiB4PSIxMzAiIHk9IjQxIiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5pbiBSPC90ZXh0PjxsaW5lIHgxPSIxMzAiIHkxPSI0OCIgeDI9IjEzMCIgeTI9Ijg2IiBzdHJva2U9ImN1cnJlbnRDb2xvciIgc3Ryb2tlLXdpZHRoPSIxLjQiPjwvbGluZT48cG9seWdvbiBwb2ludHM9IjEzMCw4OSAxMjYsODEgMTM0LDgxIiBmaWxsPSJjdXJyZW50Q29sb3IiPjwvcG9seWdvbj48dGV4dCBjbGFzcz0iY2FwIiB4PSIxMzgiIHk9IjcwIiB0ZXh0LWFuY2hvcj0ic3RhcnQiPnBvaW50cyB0bzwvdGV4dD48cmVjdCBjbGFzcz0ic29mdC1maWxsIGEtc3Ryb2tlIiB4PSIyNiIgeT0iOTEiIHdpZHRoPSIyMDgiIGhlaWdodD0iODgiIHJ4PSI3IiBzdHJva2Utd2lkdGg9IjEuNiIgLz48dGV4dCBjbGFzcz0iYS10ZXh0IGxibCIgeD0iMTMwIiB5PSIxMTciIHRleHQtYW5jaG9yPSJtaWRkbGUiPm9uZQpidWZmZXIsIHR3byBuYW1lczwvdGV4dD48dGV4dCBjbGFzcz0idmFsIG1vbm8iIHg9IjEzMCIgeT0iMTQwIiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5bOSwgNSwKNl08L3RleHQ+PHRleHQgY2xhc3M9InN1YiBtb25vIiB4PSIxMzAiIHk9IjE1NiIgdGV4dC1hbmNob3I9Im1pZGRsZSI+U0VYUCBkYXRhIMK3CjB44oCmZDJiMDwvdGV4dD48bGluZSB4MT0iMTMwIiB5MT0iMjIyIiB4Mj0iMTMwIiB5Mj0iMTg0IiBzdHJva2U9ImN1cnJlbnRDb2xvciIgc3Ryb2tlLXdpZHRoPSIxLjQiPjwvbGluZT48cG9seWdvbiBwb2ludHM9IjEzMCwxODEgMTI2LDE4OSAxMzQsMTg5IiBmaWxsPSJjdXJyZW50Q29sb3IiPjwvcG9seWdvbj48dGV4dCBjbGFzcz0iY2FwIiB4PSIxMzgiIHk9IjIwNCIgdGV4dC1hbmNob3I9InN0YXJ0Ij5wb2ludHMgdG88L3RleHQ+PHJlY3QgY2xhc3M9InN1cmYgcnVsZS1zdHJva2UiIHg9Ijg4IiB5PSIyMjQiIHdpZHRoPSI4NCIgaGVpZ2h0PSIzMiIgcng9IjUiIHN0cm9rZS13aWR0aD0iMS4yIiAvPjx0ZXh0IGNsYXNzPSJ2YWwiIHg9IjEzMCIgeT0iMjQwIiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj54PC90ZXh0Pjx0ZXh0IGNsYXNzPSJzdWIiIHg9IjEzMCIgeT0iMjUzIiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5pbiBmPC90ZXh0Pjwvc3ZnPg==)

**Shared.** `f`’s vector points straight into R’s `SEXP` buffer – same
address, no copy. Without `const()`, a write here reaches the caller’s
storage.

``` r
scale_inplace <- function(v, k) {
  argtypes(
    v |> type(borrow_vec(double)),
    k |> type(double)
  )
  for (i in seq_len(length(v))) {
    v[[i]] <- v[[i]] * k
  }
  return(v)
}
f <- ast2ast::translate(scale_inplace)

x <- c(1, 2, 3)
f(x, 10)
x   # c(10, 20, 30): x itself was modified, because f borrowed its buffer
```

Drop the `borrow_vec` – plain `v |> type(vec(double))` – and `x` stays
`c(1, 2, 3)`: the function worked on a copy.

## Boundary 2 – inside f, calling an inner fn()

The argument is already an `etr` object, not a `SEXP` – so `ref()` works
here whatever `output` you translate to. In this sense inner `fn()`
arguments behave like `XPtr` arguments.

default
![](data:image/svg+xml;base64,PHN2ZyBjbGFzcz0iZGlhZ3JhbSIgdmlld2JveD0iMCAwIDI2MCAyNzAiIHJvbGU9ImltZyIgYXJpYS1sYWJlbD0iUGFzc2luZyBhIHZhbHVlIHRvIGFuIGlubmVyIGZuOyB0aGUgaW5uZXIgZnVuY3Rpb24gcmVjZWl2ZXMgaXRzIG93biBjb3B5IG9mIHRoZSBldHIgb2JqZWN0IGF0IGEgbmV3IGFkZHJlc3MsIGFuZCBpdHMgd3JpdGVzIHN0YXkgaW5zaWRlIGl0LiI+PHJlY3QgY2xhc3M9InN1cmYgcnVsZS1zdHJva2UiIHg9Ijg4IiB5PSI4IiB3aWR0aD0iODQiIGhlaWdodD0iMzIiIHJ4PSI1IiBzdHJva2Utd2lkdGg9IjEuMiIgLz48dGV4dCBjbGFzcz0idmFsIiB4PSIxMzAiIHk9IjI0IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj52ZWM8L3RleHQ+PHRleHQgY2xhc3M9InN1YiIgeD0iMTMwIiB5PSIzNSIgdGV4dC1hbmNob3I9Im1pZGRsZSI+aW4gZjwvdGV4dD48bGluZSB4MT0iMTMwIiB5MT0iNDIiIHgyPSIxMzAiIHkyPSI1OSIgc3Ryb2tlPSJjdXJyZW50Q29sb3IiIHN0cm9rZS13aWR0aD0iMS40Ij48L2xpbmU+PHBvbHlnb24gcG9pbnRzPSIxMzAsNjIgMTI2LDU0IDEzNCw1NCIgZmlsbD0iY3VycmVudENvbG9yIj48L3BvbHlnb24+PHRleHQgY2xhc3M9ImNhcCIgeD0iMTM4IiB5PSI1NCIgdGV4dC1hbmNob3I9InN0YXJ0Ij5ob2xkczwvdGV4dD48cmVjdCBjbGFzcz0ic3VyZiBydWxlLXN0cm9rZSIgeD0iMjQiIHk9IjY0IiB3aWR0aD0iMjEyIiBoZWlnaHQ9IjQyIiByeD0iNSIgc3Ryb2tlLXdpZHRoPSIxLjIiIC8+PHRleHQgY2xhc3M9InZhbCBtb25vIiB4PSIxMzAiIHk9Ijg0IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5bOSwgNSwKNl08L3RleHQ+PHRleHQgY2xhc3M9InN1YiBtb25vIiB4PSIxMzAiIHk9Ijk3IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5ldHIKb2JqZWN0IMK3IDB44oCmZDJiMDwvdGV4dD48bGluZSB4MT0iMTMwIiB5MT0iMTA4IiB4Mj0iMTMwIiB5Mj0iMTUwIiBzdHJva2U9ImN1cnJlbnRDb2xvciIgc3Ryb2tlLXdpZHRoPSIxLjQiIHN0cm9rZS1kYXNoYXJyYXk9IjQgMyI+PC9saW5lPjxwb2x5Z29uIHBvaW50cz0iMTMwLDE1MyAxMjYsMTQ1IDEzNCwxNDUiIGZpbGw9ImN1cnJlbnRDb2xvciI+PC9wb2x5Z29uPjx0ZXh0IGNsYXNzPSJjYXAiIHg9IjE0MCIgeT0iMTMzIiB0ZXh0LWFuY2hvcj0ic3RhcnQiPmNvcHkgb24KY2FsbDwvdGV4dD48cmVjdCBjbGFzcz0ic3VyZiBydWxlLXN0cm9rZSIgeD0iMjQiIHk9IjE1NSIgd2lkdGg9IjIxMiIgaGVpZ2h0PSI0MiIgcng9IjUiIHN0cm9rZS13aWR0aD0iMS4yIiAvPjx0ZXh0IGNsYXNzPSJ2YWwgbW9ubyIgeD0iMTMwIiB5PSIxNzUiIHRleHQtYW5jaG9yPSJtaWRkbGUiPls5LCA1LAo2XTwvdGV4dD48dGV4dCBjbGFzcz0ic3ViIG1vbm8iIHg9IjEzMCIgeT0iMTg4IiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5mcmVzaCBjb3B5IMK3CjB44oCmMjJiMDwvdGV4dD48bGluZSB4MT0iMTMwIiB5MT0iMjM4IiB4Mj0iMTMwIiB5Mj0iMjAyIiBzdHJva2U9ImN1cnJlbnRDb2xvciIgc3Ryb2tlLXdpZHRoPSIxLjQiPjwvbGluZT48cG9seWdvbiBwb2ludHM9IjEzMCwxOTkgMTI2LDIwNyAxMzQsMjA3IiBmaWxsPSJjdXJyZW50Q29sb3IiPjwvcG9seWdvbj48dGV4dCBjbGFzcz0iY2FwIiB4PSIxMzgiIHk9IjIyMyIgdGV4dC1hbmNob3I9InN0YXJ0Ij5ob2xkczwvdGV4dD48cmVjdCBjbGFzcz0ic3VyZiBydWxlLXN0cm9rZSIgeD0iODgiIHk9IjIzOCIgd2lkdGg9Ijg0IiBoZWlnaHQ9IjMyIiByeD0iNSIgc3Ryb2tlLXdpZHRoPSIxLjIiIC8+PHRleHQgY2xhc3M9InZhbCIgeD0iMTMwIiB5PSIyNTQiIHRleHQtYW5jaG9yPSJtaWRkbGUiPnk8L3RleHQ+PHRleHQgY2xhc3M9InN1YiIgeD0iMTMwIiB5PSIyNjUiIHRleHQtYW5jaG9yPSJtaWRkbGUiPmluIGc8L3RleHQ+PC9zdmc+)

**Copied.** The inner function `g` gets its own copy of the `etr`
object. Whatever `g` writes stays in `g`.

y \|\> type(vec(double)) \|\> ref()
![](data:image/svg+xml;base64,PHN2ZyBjbGFzcz0iZGlhZ3JhbSIgdmlld2JveD0iMCAwIDI2MCAyNzAiIHJvbGU9ImltZyIgYXJpYS1sYWJlbD0iV2l0aCByZWYsIHRoZSBpbm5lciBmdW5jdGlvbiBhbmQgaXRzIGNhbGxlciBib3RoIG5hbWUgb25lIGV0ciBvYmplY3Q7IGFmdGVyIHRoZSBpbm5lciBmdW5jdGlvbiByZXR1cm5zLCB0aGUgY2hhbmdlcyBhcmUgc3RpbGwgdGhlcmUsIHVubGlrZSBub3JtYWwgUi4iPjxyZWN0IGNsYXNzPSJzdXJmIHJ1bGUtc3Ryb2tlIiB4PSI4OCIgeT0iMTQiIHdpZHRoPSI4NCIgaGVpZ2h0PSIzMiIgcng9IjUiIHN0cm9rZS13aWR0aD0iMS4yIiAvPjx0ZXh0IGNsYXNzPSJ2YWwiIHg9IjEzMCIgeT0iMzAiIHRleHQtYW5jaG9yPSJtaWRkbGUiPnZlYzwvdGV4dD48dGV4dCBjbGFzcz0ic3ViIiB4PSIxMzAiIHk9IjQxIiB0ZXh0LWFuY2hvcj0ibWlkZGxlIj5pbiBmPC90ZXh0PjxsaW5lIHgxPSIxMzAiIHkxPSI0OCIgeDI9IjEzMCIgeTI9Ijg2IiBzdHJva2U9ImN1cnJlbnRDb2xvciIgc3Ryb2tlLXdpZHRoPSIxLjQiPjwvbGluZT48cG9seWdvbiBwb2ludHM9IjEzMCw4OSAxMjYsODEgMTM0LDgxIiBmaWxsPSJjdXJyZW50Q29sb3IiPjwvcG9seWdvbj48dGV4dCBjbGFzcz0iY2FwIiB4PSIxMzgiIHk9IjcwIiB0ZXh0LWFuY2hvcj0ic3RhcnQiPnBvaW50cyB0bzwvdGV4dD48cmVjdCBjbGFzcz0ic29mdC1maWxsIGEtc3Ryb2tlIiB4PSIyNiIgeT0iOTEiIHdpZHRoPSIyMDgiIGhlaWdodD0iODgiIHJ4PSI3IiBzdHJva2Utd2lkdGg9IjEuNiIgLz48dGV4dCBjbGFzcz0iYS10ZXh0IGxibCIgeD0iMTMwIiB5PSIxMTciIHRleHQtYW5jaG9yPSJtaWRkbGUiPnNhbWUKb2JqZWN0LCB0d28gbmFtZXM8L3RleHQ+PHRleHQgY2xhc3M9InZhbCBtb25vIiB4PSIxMzAiIHk9IjE0MCIgdGV4dC1hbmNob3I9Im1pZGRsZSI+WzksIDUsCjZdPC90ZXh0Pjx0ZXh0IGNsYXNzPSJzdWIgbW9ubyIgeD0iMTMwIiB5PSIxNTYiIHRleHQtYW5jaG9yPSJtaWRkbGUiPmV0ciBvYmplY3QgwrcKMHjigKZkMmIwPC90ZXh0PjxsaW5lIHgxPSIxMzAiIHkxPSIyMjIiIHgyPSIxMzAiIHkyPSIxODQiIHN0cm9rZT0iY3VycmVudENvbG9yIiBzdHJva2Utd2lkdGg9IjEuNCI+PC9saW5lPjxwb2x5Z29uIHBvaW50cz0iMTMwLDE4MSAxMjYsMTg5IDEzNCwxODkiIGZpbGw9ImN1cnJlbnRDb2xvciI+PC9wb2x5Z29uPjx0ZXh0IGNsYXNzPSJjYXAiIHg9IjEzOCIgeT0iMjA0IiB0ZXh0LWFuY2hvcj0ic3RhcnQiPnBvaW50cyB0bzwvdGV4dD48cmVjdCBjbGFzcz0ic3VyZiBydWxlLXN0cm9rZSIgeD0iODgiIHk9IjIyNCIgd2lkdGg9Ijg0IiBoZWlnaHQ9IjMyIiByeD0iNSIgc3Ryb2tlLXdpZHRoPSIxLjIiIC8+PHRleHQgY2xhc3M9InZhbCIgeD0iMTMwIiB5PSIyNDAiIHRleHQtYW5jaG9yPSJtaWRkbGUiPnk8L3RleHQ+PHRleHQgY2xhc3M9InN1YiIgeD0iMTMwIiB5PSIyNTMiIHRleHQtYW5jaG9yPSJtaWRkbGUiPmluIGc8L3RleHQ+PC9zdmc+)

**Shared.** `g` works on the caller’s object itself. After `g` returns,
the changes are still there – the one place ast2ast behaves unlike base
R.

``` r
demo <- function(v) {
  argtypes(v |> type(vec(double)))

  double_it <- fn(
    argtypes(out |> type(vec(double)) |> ref()),
    return(void),
    {
      for (i in seq_len(length(out))) {
        out[[i]] <- out[[i]] * 2
      }
    }
  )

  double_it(v)   # v is filled in place -- no copy, no allocation
  return(v)
}
f <- ast2ast::translate(demo)
f(c(1, 2, 3))    # c(2, 4, 6)
```

Without `|> ref()` on `out`, `double_it` would double a private copy and
`v` would come back unchanged. This is the mechanism behind the
“preallocate a buffer once, let an inner function fill it every
iteration” pattern – it removes a per-call allocation from hot loops.

note`ref()` on an argument of the *outer* function is ignored, with a
warning. Converting R’s `SEXP` into an `etr` object has already
happened, so there is no shared handle left to pass by reference. Use
`borrow_vec()` / `borrow_mat()` to skip the copy at that boundary.

## In one table

| Keyword | Boundary | Copies the data | Writes visible to caller |
|----|----|:--:|:--:|
| *(default)* | R → translated `f` | yes | no |
| `borrow_vec()` / `borrow_mat()` | R → translated `f` | no | yes † |
| *(default)* | `f` → inner `fn()` | yes | no |
| `\|> ref()` | `f` → inner `fn()` | no | yes |
| `\|> ref()` | R → translated `f` | -- ignored, warning -- |  |

† unless the argument is also marked `const()`.

## The short version

**borrow** = don’t copy the data. **ref** = don’t copy the object.

The observable rule, without pointers or `SEXP` in it: a *copied*
argument’s changes stop at the function; a *shared* argument’s changes
are still there after it returns. The addresses in the figures are
shortened from a real run of `vec <- c(9, 5, 6)` – `0x...d2b0` is its
storage, `0x...22b0` a fresh allocation.
