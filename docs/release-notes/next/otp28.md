* The node is built with Erlang/OTP 28 (previously OTP 26), using cowboy 2.21 and rebar3 3.28.
  Release packages and docker images are built on Ubuntu 22.04 and run on Ubuntu 22.04 and 24.04
  (libssl 3 and `libsodium.so.23` are required); Ubuntu 20.04 is no longer supported.
* Preflight (`OPTIONS`) responses of the HTTP API now include an `allow` header, as sent by the
  newer cowboy.
