# ChangeLog

## 3.4.22

* Support only network 4 on Windows
  [#1205](https://github.com/yesodweb/wai/pull/1205)

## 3.4.21

* warp-tls: test the single timeout of a stalled handshake only with warp 3.5
  [#1197](https://github.com/yesodweb/wai/pull/1197)

## 3.4.20

Requires tls 2.6.4 or later in the 2.6 series.
`ClientClosedConnectionPrematurely` is deprecated: warp's
`ConnectionClosedByPeer` is thrown instead.

* Builds with warp 3.5, giving warp a `ConnMaker`.
* warp-tls: receive buffers hold a full TLS record (16 KiB + 2053 bytes),
  so `recvN` no longer copies a full record out of two buffers.
  [#1187](https://github.com/yesodweb/wai/pull/1187)
* warp-tls: stop through tls's give-up functions
  [#1194](https://github.com/yesodweb/wai/pull/1194)

## 3.4.19

* warp-tls: build with tls 2.6
  [#1174](https://github.com/yesodweb/wai/pull/1174)

## 3.4.18

* warp-tls: build with warp before 3.4.18 again
  [#1167](https://github.com/yesodweb/wai/pull/1167)

## 3.4.17

Requires network 3.2.12.

* The listening socket, and a connection socket no TLS context or
  connection thread uses yet, are closed with `unsafeClose`.
* With warp 3.4.21's `setUnsafeClose`, a TLS connection is closed with
  `unsafeGracefulClose`.
* Sends use network's `sendAllWith`, so warp's timeout reaches a send on
  Windows too, and close_notify is given a quarter of the timeout, at
  most a second.
* A send after the peer's close_notify is dropped.  The GOAWAY which ends
  an HTTP/2 connection the client has closed used to reach
  `settingsOnException` as `PostHandshake Error_EOF`.

## 3.4.16

`tlsEarlyDataSize` defaults to 0, so 0-RTT is off unless a server asks for
it: a request in early data is replayable and warp-tls has no RFC 8470
handling.

* Let a server say how much TLS early data it accepts.
  [#1145](https://github.com/yesodweb/wai/pull/1145)

## 3.4.15

* The first read of a connection is given up on when the handshake
  deadline passes, rather than interrupted by `timeout`, which does not
  reach a socket call on Windows.

## 3.4.14.1

* The accept loop is stopped the way warp's is, by being told rather than by
  having its socket closed under it.  This needs `warp` 3.5.0 or later; built
  against an earlier one, warp-tls is as it was.  It needs what warp needs,
  too: not Windows, and `network` 3.2.2 or later.
  [#1123](https://github.com/yesodweb/wai/pull/1123)

* Build with `warp-3.5.0`.
  [#1095](https://github.com/yesodweb/wai/pull/1095)

## 3.4.14

* Build with `warp-3.4.13`.
  [#1071](https://github.com/yesodweb/wai/pull/1071)

## 3.4.13

* Introduced new smart constructor `tlsSettingsSni` to make it more convenient
  to dynamically change certificates. Deprecates `tlsSettingsRef` and
  `tlsSettingsChainRef`.
  [#1025](https://github.com/yesodweb/wai/pull/1025)

## 3.4.12

* Rethrowing asynchronous exceptions
  [#1013](https://github.com/yesodweb/wai/pull/1013)

## 3.4.11

* Removing `unliftio`.

## 3.4.10

* Removed `data-default` dependency entirely. Does now require `>= tls-2.1.3`.
  [#1011](https://github.com/yesodweb/wai/pull/1011)

## 3.4.9

* Using `timeout` for `handshake` to prevent thread leaks.

## 3.4.8

* Substituted `data-default-class` for `data-default` [#1010](https://github.com/yesodweb/wai/pull/1010)

## 3.4.7

* Expose `attachConn` to use post-handshake TLS connection.
  [#1007](https://github.com/yesodweb/wai/pull/1007)

## 3.4.6

* Preparing for tls v2.1

## 3.4.5

* Making mkConn of WarpTLS interruptible
  [#984](https://github.com/yesodweb/wai/pull/984)

## 3.4.4

* Allow warp v3.4.

## 3.4.3

* Install shutdown handlers passed via `Settings` to `run...` functions

## 3.4.2

* Requiring warp v3.3.29.

## 3.4.1

* Supporting `tls` v1.8.0.

## 3.4.0

* Major version up to deprecate v3.3.7 due to the incompatibility
  against cryptonite.

## 3.3.7

* Using crypton instead of cryptonite.
  [#931](https://github.com/yesodweb/wai/pull/931)

## 3.3.6

* Setting FD_CLOEXEC on the listening socket.
  [#923](https://github.com/yesodweb/wai/pull/923)

## 3.3.5

* Switching the version of the "recv" package from 0.0.x to 0.1.x.

## 3.3.4

* Integrated customizable `accept` hook from `Network.Wai.Handler.Warp.Settings` (cf. `setAccept`)
  [#912](https://github.com/yesodweb/wai/pull/912)
* Adjusted `httpOverTls` because of the factoring out of `Network.Wai.Handler.Warp.Recv` to its own package `recv` in the `warp` package.
  [#899](https://github.com/yesodweb/wai/pull/899)

## 3.3.3

* Creating a bigger buffer when the current one is too small to fit the Builder
  [#895](https://github.com/yesodweb/wai/pull/895)
* Expose TLS.supportedHashSignatures via TLSSettings
  [#872](https://github.com/yesodweb/wai/pull/872)

## 3.3.2

* Providing the Internal module.
  [#841](https://github.com/yesodweb/wai/issues/841)

## 3.3.1

* Move exception handling over to `unliftio` for better async exception support [#845](https://github.com/yesodweb/wai/issues/845)
* Cleanly close connection when client closes connection prematurely [#844](https://github.com/yesodweb/wai/issues/844)

## 3.3.0

* Breaking changes: certFile and keyFile are not exported anymore.
* Allow TLS credentials to be retrieved from an IORef.
  [#806](https://github.com/yesodweb/wai/pull/806)

## 3.2.12

* A config field: tlsCredentials and tlsSessionManager.
  [#805](https://github.com/yesodweb/wai/pull/805)

## 3.2.11

* Ignoring an exception from shutdown (gracefulClose).

## 3.2.10

* Passing client certificate, if any, to Warp
  [#783](https://github.com/yesodweb/wai/pull/783)

## 3.2.9

* Cooperating setGracefulCloseTimeout1 and setGracefulCloseTimeout2 of Warp.
  [#782](https://github.com/yesodweb/wai/pull/782)

## 3.2.8

* Using gracefullClose of network 3.1.1 or later if available.

## 3.2.7

* Relaxing version constraint.

## 3.2.6

* Using the Strict and StrictData language extensions for GHC >8.
  [#752](https://github.com/yesodweb/wai/pull/752)

## 3.2.5

* When tls 1.5.0 is available, TLS 1.3 is automatically supported.

## 3.2.4.3

* Using warp >= 3.2.17.

## 3.2.4.2

* Ignore socket errors while sending `close_notify` [#640](https://github.com/yesodweb/wai/issues/640)

## 3.2.4

* Using tls-session-manager.

## 3.2.3

* Stop using obsoleted APIs of network.

## 3.2.2

* New settting parameter: tlsServerDHEParams [#556](https://github.com/yesodweb/wai/pull/556)
* Preventing socket leakage [#559](https://github.com/yesodweb/wai/pull/559)

## 3.2.1

* Removing dependency to cprng-aes.

## 3.2.0

* Major version up due to breaking changes.
* runHTTP2TLS and runHTTP2TLSSocket were removed.

## 3.1.4

* Add an option to disable HTTP2 [#450](https://github.com/yesodweb/wai/pull/450)

## 3.1.3

* Removing SHA 512 and SHA 384 from supportedCiphers to rescue Safari and golang. [#429](https://github.com/yesodweb/wai/issues/429)

## 3.1.2

* [Getting Rating A from the SSL Server Test](http://www.yesodweb.com/blog/2015/08/ssl-server-test)

## 3.1.1

* Converting "send: resource vanished (Broken pipe)" to ConnectionClosedByPeer. [#421](https://github.com/yesodweb/wai/issues/421)

## 3.1.0

* Supporting HTTP/2 [#399](https://github.com/yesodweb/wai/pull/399)
* Removing RC4 [#400](https://github.com/yesodweb/wai/issues/400)

## 3.0.4.2

* tls 1.3 support [#390](https://github.com/yesodweb/wai/issues/390)

## 3.0.4.1

* Fix for leaked FDs [#378](https://github.com/yesodweb/wai/issues/378)

## 3.0.4

* Replace `acceptSafe` with `accept`, see [#361](https://github.com/yesodweb/wai/issues/361)

## 3.0.3

* Support chain certs [#349](https://github.com/yesodweb/wai/pull/349)

## 3.0.2

* Allow warp-tls to request client certificates. [#337](https://github.com/yesodweb/wai/pull/337)

## 3.0.1.4

Add additional Diffie-Hellman RSA and DSA ciphers to warp-tls.

## 3.0.1.3

[Unable to allow insecure connections with warp-tls #324](https://github.com/yesodweb/wai/issues/324)

## 3.0.1.2

[Make sure Timer is tickled in sendfile. #323](https://github.com/yesodweb/wai/pull/323)

## 3.0.1

[Support for in-memory certificates and keys](https://github.com/yesodweb/wai/issues/301)
