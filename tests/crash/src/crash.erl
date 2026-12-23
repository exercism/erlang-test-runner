-module(crash).

-export([divide/2, stop/0, throws/0]).

divide(A, B) -> A div B.

stop() -> exit(stopped).

throws() -> throw(oops).
