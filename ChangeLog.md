# ChangeLog for http2

## 5.5.4

* Require network 4.0.1 on Windows
  [#298](https://github.com/kazu-yamamoto/http2/pull/298)

## 5.5.3

* Require network 4.0 on Windows
  [#297](https://github.com/kazu-yamamoto/http2/pull/297)

## 5.5.2

* Take field blocks as large as maxHeaderListSize
  [#295](https://github.com/kazu-yamamoto/http2/pull/295)
* Limit bursts and lasting rates of stream resets separately
  [#296](https://github.com/kazu-yamamoto/http2/pull/296)

## 5.5.1

* Take time-manager 0.5.3 and network-run 0.9.0 from Hackage
  [#279](https://github.com/kazu-yamamoto/http2/pull/279)
* util: require network-run 0.9 for h2c-client and h2c-server
  [#280](https://github.com/kazu-yamamoto/http2/pull/280)
* util: follow the util program spec
  [#281](https://github.com/kazu-yamamoto/http2/pull/281)
* Refuse malformed fields as RFC 9113 asks
  [#282](https://github.com/kazu-yamamoto/http2/pull/282)
* Do not write past the write buffer in cioWriteBytes
  [#283](https://github.com/kazu-yamamoto/http2/pull/283)
* Refuse any other frame within a field block
  [#284](https://github.com/kazu-yamamoto/http2/pull/284)
* Apply the peer's SETTINGS and open streams atomically
  [#285](https://github.com/kazu-yamamoto/http2/pull/285)
* Split and reassemble PUSH_PROMISE larger than a frame
  [#286](https://github.com/kazu-yamamoto/http2/pull/286)
* Signal the smallest dynamic table size limit and the final one
  [#287](https://github.com/kazu-yamamoto/http2/pull/287)
* Apply settings below the defaults once they are acknowledged
  [#288](https://github.com/kazu-yamamoto/http2/pull/288)
* End a streaming body even while the window is shut
  [#289](https://github.com/kazu-yamamoto/http2/pull/289)
* Give up waiting for a pushed response as well
  [#290](https://github.com/kazu-yamamoto/http2/pull/290)
* Accept unusual but valid frames from the peer
  [#291](https://github.com/kazu-yamamoto/http2/pull/291)
* Report a truncated block from decodeHeader as well
  [#292](https://github.com/kazu-yamamoto/http2/pull/292)
* Never announce a connection window below 65535
  [#293](https://github.com/kazu-yamamoto/http2/pull/293)
* Ignore the priority of a stream which depends on itself
  [#294](https://github.com/kazu-yamamoto/http2/pull/294)

## 5.5.0

Breaking: the server's `runWith` and `runIOWith` are removed; use
`runGracefully` and `runIOGracefully`, which take the `STM` action last.
The client's `runWith` gives up when its `STM` action fires.  Each
connection is supervised by one watchdog, set by `confTimeout`.
Requires http-semantics 0.5, network-control 0.2 and time-manager 0.5.3.

* Supervise each connection with one watchdog instead of per-stream timers
  [#213](https://github.com/kazu-yamamoto/http2/pull/213)
* Follow network-control 0.2, whose flow amounts are Int64
  [#242](https://github.com/kazu-yamamoto/http2/pull/242)
* Let the library's threads return when the connection is done
  [#243](https://github.com/kazu-yamamoto/http2/pull/243)
* Let a client give up on a request or the connection
  [#244](https://github.com/kazu-yamamoto/http2/pull/244)
* Follow http-semantics 0.5: its errors, and giving up with a result
  [#245](https://github.com/kazu-yamamoto/http2/pull/245)
* Ask a quiet peer for a sign of life, and end an unused connection normally
  [#246](https://github.com/kazu-yamamoto/http2/pull/246)
* Let confReadNWith and confSendAllWith take the STM action last
  [#247](https://github.com/kazu-yamamoto/http2/pull/247)
* Use WinIO on Windows for what opens sockets, as network 4 needs
  [#248](https://github.com/kazu-yamamoto/http2/pull/248)
* Use WinIO on Windows only with a GHC network 4 supports
  [#249](https://github.com/kazu-yamamoto/http2/pull/249)
* Throw RequestIsUnprocessed for a request the peer's GOAWAY leaves unprocessed
  [#250](https://github.com/kazu-yamamoto/http2/pull/250)
* Quiet the threads of a stream ending on what the peer did
  [#251](https://github.com/kazu-yamamoto/http2/pull/251)
* Tell the waiter of an output that failed, and end the connection on a failed write
  [#252](https://github.com/kazu-yamamoto/http2/pull/252)
* Mask a client request until the cleanup of its stream is in place
  [#253](https://github.com/kazu-yamamoto/http2/pull/253)
* Run the receiver, the sender and the rest under thread managers, not async, and stop them before the last GOAWAY
  [#254](https://github.com/kazu-yamamoto/http2/pull/254)
* Give up waiting for the preface once the server goes away
  [#255](https://github.com/kazu-yamamoto/http2/pull/255)
* Ignore any synchronous failure of the last GOAWAY
  [#256](https://github.com/kazu-yamamoto/http2/pull/256)
* Keep asynchronous exceptions to the threads they are thrown to
  [#257](https://github.com/kazu-yamamoto/http2/pull/257)
* Close gracefully in the server example and h2c-server
  [#258](https://github.com/kazu-yamamoto/http2/pull/258)
* Give up on a client's last writes
  [#259](https://github.com/kazu-yamamoto/http2/pull/259)
* Arm the last resort only when it is needed, and end an unfinished body with an error
  [#260](https://github.com/kazu-yamamoto/http2/pull/260)
* Drop a response whose request was given up while its headers were decoded
  [#261](https://github.com/kazu-yamamoto/http2/pull/261)
* Use unsafeBufferIO and http-semantics 0.5
  [#262](https://github.com/kazu-yamamoto/http2/pull/262)
* Fail a request made or waiting after the connection has ended
  [#263](https://github.com/kazu-yamamoto/http2/pull/263)
* Give up on a draining connection which makes no progress
  [#264](https://github.com/kazu-yamamoto/http2/pull/264)
* Fix the flaky stalled-body test in WatchdogSpec
  [#265](https://github.com/kazu-yamamoto/http2/pull/265)
* util: stop h2c-server and h2c-client by event polling
  [#266](https://github.com/kazu-yamamoto/http2/pull/266)
* Add runGracefully and runIOGracefully
  [#267](https://github.com/kazu-yamamoto/http2/pull/267)
* Give the application's threads a second to end once the connection has ended
  [#268](https://github.com/kazu-yamamoto/http2/pull/268)
* Rename internal goaway and half-close helpers
  [#269](https://github.com/kazu-yamamoto/http2/pull/269)
* Client runWith, and remove the server's deprecated runWith/runIOWith
  [#270](https://github.com/kazu-yamamoto/http2/pull/270)
* util: signals, exit codes and options as the other packages' util take them
  [#271](https://github.com/kazu-yamamoto/http2/pull/271)
* Bump the version to 5.5.0, fix @since and require network-run 0.9
  [#272](https://github.com/kazu-yamamoto/http2/pull/272)
* Follow time-manager's stopGracefullyAfter and forkManagedResult
  [#273](https://github.com/kazu-yamamoto/http2/pull/273)
* util: report IO errors in one line and say "Gave up" as tls does
  [#274](https://github.com/kazu-yamamoto/http2/pull/274)
* Unwrap the Maybe in refuseIfOddClosed with case
  [#275](https://github.com/kazu-yamamoto/http2/pull/275)
* util: second Ctrl-C on Windows throws UserInterrupt, exits with 1
  [#276](https://github.com/kazu-yamamoto/http2/pull/276)

* Fixes from the final event-polling audit
  [#277](https://github.com/kazu-yamamoto/http2/pull/277)

* util: drop async from h2c-client
  [#278](https://github.com/kazu-yamamoto/http2/pull/278)

## 5.4.14

* Validate CONNECT requests like the others.
* Do not push on a request with no :scheme or authority.

## 5.4.13

* `Config` gains `confSendAllWith` and `confReadNWith`, a send and a read
  which take an `STM` action to give up on.  `allocSimpleConfigWith` fills
  them with network's `sendAllWith` and `recvWith`.  With them, a write the
  peer does not read is given up on once it has taken the whole timeout,
  and the receiver is stopped after a GOAWAY without being interrupted.
* `runWith` and `runIOWith` take an `STM` action.  When it fires, the server
  sends GOAWAY(NO_ERROR) with the largest stream identifier and a PING, then,
  once the PING is answered or a second has passed, GOAWAY with the last
  stream taken.  Streams above it are refused with REFUSED_STREAM, and the
  connection is closed when those below it are done (RFC 9113, section 6.8).
* A stream is half-closed in the transaction which queues the end of its
  body.  A client which had read the whole response could find the stream
  still open and reset it; enough such resets made the peer close the
  connection with "too many rst_stream".
* Give up on a write which takes the whole timeout.
  [#233](https://github.com/kazu-yamamoto/http2/pull/233)
* Stop the receiver in STM when its reads can give up.
  [#234](https://github.com/kazu-yamamoto/http2/pull/234)
* Start no GOAWAY thread for run and runIO.
  [#235](https://github.com/kazu-yamamoto/http2/pull/235)
* Stop the receiver rather than cancel it when the sender fails first.
  [#238](https://github.com/kazu-yamamoto/http2/pull/238)
* Requires network 3.2.12.
* Allows iproute 1.8 and unix-time 0.6.

## 5.4.12

* Close a connection's streams before waiting for its threads.
  [#232](https://github.com/kazu-yamamoto/http2/pull/232)

## 5.4.11

* `allocSimpleConfigWith` is `allocSimpleConfig'` with an `STM` action beside
  each receive.  When it fires, the reader ends as it does at end of input,
  so a connection can be stopped without closing its socket under the reader
  or throwing into it -- neither of which works on every platform.

## 5.4.10

* `decodeSophisticated` has the type it had before 5.4.9; the header list
  size limit moved to an unexported function.
  [#226](https://github.com/kazu-yamamoto/http2/pull/226)
* A `runIO` connection ends, with a GOAWAY, once the application says it is
  done.
  [#228](https://github.com/kazu-yamamoto/http2/pull/228)
* The threads of a connection are waited for, up to five seconds, before
  its streams are closed and the caller tears the connection down.
  [#228](https://github.com/kazu-yamamoto/http2/pull/228)
* Requires `time-manager` 0.5.

## 5.4.9

* Bound the decoded size of a field block (CVE-2026-49975).
  [#216](https://github.com/kazu-yamamoto/http2/pull/216)
* Follow-ups to the header list size limit (CVE-2026-49975).
  [#217](https://github.com/kazu-yamamoto/http2/pull/217)
* Reset the stream of a server handler that fails.
  [#218](https://github.com/kazu-yamamoto/http2/pull/218)
* Reset the stream when a streaming body throws.
  [#219](https://github.com/kazu-yamamoto/http2/pull/219)
* Reset the stream of a client request interrupted before its response.
  [#220](https://github.com/kazu-yamamoto/http2/pull/220)
* Throw away the request body its handler did not read.
  [#221](https://github.com/kazu-yamamoto/http2/pull/221)
* Stop reading a peer that does not read what we send.
  [#222](https://github.com/kazu-yamamoto/http2/pull/222)
* Check the body against its content-length before delivering it.
  [#223](https://github.com/kazu-yamamoto/http2/pull/223)
* Ignore trailers on a stream we have reset.
  [#224](https://github.com/kazu-yamamoto/http2/pull/224)
* Apply the table size updates of a block at once.
  [#225](https://github.com/kazu-yamamoto/http2/pull/225)

## 5.4.8

* Reset a stream cancelled with an asynchronous exception instead of
  closing the connection.
  [#214](https://github.com/kazu-yamamoto/http2/pull/214)
* Server: tickle the worker's timer on sending, so that a response
  streamed longer than the timeout is not killed.
  [#174](https://github.com/kazu-yamamoto/http2/pull/174)
* `freeSimpleConfig` no longer calls the no-op `killManager`.
  Timeout actions registered with `confTimeoutManager` must be
  cancelled by their owner.
  [#215](https://github.com/kazu-yamamoto/http2/pull/215)

## 5.4.7

* Decode a Huffman-coded field value longer than 4096 octets.
  [#201](https://github.com/kazu-yamamoto/http2/pull/201)
* Accept a header block with no fields, as empty trailers are sent.
  [#202](https://github.com/kazu-yamamoto/http2/pull/202)
* Decode a malformed field block to the end and reset only its stream.
  [#211](https://github.com/kazu-yamamoto/http2/pull/211)
* Give the padding of DATA frames back to the flow control windows.
  [#204](https://github.com/kazu-yamamoto/http2/pull/204)
* Charge refused or ignored DATA to the connection window.
  [#205](https://github.com/kazu-yamamoto/http2/pull/205)
* Client: reset with CANCEL a response not read to the end.
  [#207](https://github.com/kazu-yamamoto/http2/pull/207)
* Client: give back the window used by unwanted pushes.
  [#208](https://github.com/kazu-yamamoto/http2/pull/208)
* Do not count padding into the length checked against content-length.
  [#203](https://github.com/kazu-yamamoto/http2/pull/203)
* Make no push when the client allows no concurrent streams.
  [#206](https://github.com/kazu-yamamoto/http2/pull/206)
* Include running streams in the last stream identifier of GOAWAY.
  [#209](https://github.com/kazu-yamamoto/http2/pull/209)
* Let streams up to the last stream identifier finish after a GOAWAY
  with NO_ERROR.
  [#210](https://github.com/kazu-yamamoto/http2/pull/210)
* Send frames other than DATA while the connection window is shut.
  [#212](https://github.com/kazu-yamamoto/http2/pull/212)

## 5.4.6

* Security: count the resets we send against `rstRateLimit`
  (MadeYouReset, CVE-2025-8671).
  [#190](https://github.com/kazu-yamamoto/http2/pull/190)
* Security: do not create a stream for a PRIORITY frame.
  [#195](https://github.com/kazu-yamamoto/http2/pull/195)
* Security: treat an overflowing SETTINGS_INITIAL_WINDOW_SIZE as
  FLOW_CONTROL_ERROR.
  [#196](https://github.com/kazu-yamamoto/http2/pull/196)
* Fix the HPACK dynamic table when it is full.
  [#192](https://github.com/kazu-yamamoto/http2/pull/192)
* Fix encoding a Huffman-coded string of 16K or more.
  [#188](https://github.com/kazu-yamamoto/http2/pull/188)
* Send and receive large header blocks with CONTINUATION frames, and keep
  decoding the header blocks of reset streams.  Thanks to Edsko de Vries.
  [#187](https://github.com/kazu-yamamoto/http2/pull/187)
  [#189](https://github.com/kazu-yamamoto/http2/pull/189)
* Fix a race that lost a stream's half-closed state.
  [#193](https://github.com/kazu-yamamoto/http2/pull/193)
* Client: accept a response with no content but a non-zero
  content-length.
  [#194](https://github.com/kazu-yamamoto/http2/pull/194)
* Client: a request that fails before it is queued no longer blocks later
  ones.
  [#198](https://github.com/kazu-yamamoto/http2/pull/198)
* Server push: send PUSH_PROMISE before the response and close pushed
  streams.
  [#199](https://github.com/kazu-yamamoto/http2/pull/199)
* Fix an upload through `runIO` larger than the stream's window.
  [#200](https://github.com/kazu-yamamoto/http2/pull/200)
* Tests: work around a GHC 9.12 miscompilation.
  [#197](https://github.com/kazu-yamamoto/http2/pull/197)

## 5.4.5

* Security: check the length of a frame payload before decoding its
  fixed-size fields.
  [#182](https://github.com/kazu-yamamoto/http2/pull/182)
* Security: bound HPACK integer decoding.
  [#181](https://github.com/kazu-yamamoto/http2/pull/181)
* Give a stream's concurrency slot back only once on RST_STREAM.
  [#178](https://github.com/kazu-yamamoto/http2/pull/178)
* Stop the worker of a stream reset while its response is produced.
  [#179](https://github.com/kazu-yamamoto/http2/pull/179)
* Reset the stream, not the connection, on a stream error.
  [#183](https://github.com/kazu-yamamoto/http2/pull/183)
* Refuse a stream over `SETTINGS_MAX_CONCURRENT_STREAMS` with
  RST_STREAM(REFUSED_STREAM).
  [#184](https://github.com/kazu-yamamoto/http2/pull/184)
* `DecodeError` has a new constructor, `TooLargeInteger`.
* A malformed request reaches a client as `StreamResetIsReceived`.

## 5.4.4

* Improvements for dealing with RST_STREAM
  [#172](https://github.com/kazu-yamamoto/http2/pull/172)

## 5.4.3

* auxSendInformational: gate usage with CPP to http-semantics >= 0.4.1
  [#170](https://github.com/kazu-yamamoto/http2/pull/170)

## 5.4.2

* Support informational (1xx) responses, e.g. 103 Early Hints. Servers can send
  them via `auxSendInformational`; clients can observe them via the new
  `confOnInformational` callback in `Config`.
  [#168](https://github.com/kazu-yamamoto/http2/pull/168)

## 5.4.1

* Ensure sender notices when receiver has terminated.
  [#167](https://github.com/kazu-yamamoto/http2/pull/167)

## 5.4.0

* Providing `defaultConfig`.
* Except the item above, this version is identical to v5.3.11 which
 includes breaking changes and is thus deprecated.

## 5.3.11

* Implementing `auxSendPing` for client.
* Server and client terminates their threads in the right order.
* Using `copy` in frame decoders to avoid potential fragmentation of
  `ByteString`.
* Defining `confReadNTimeout` (default to `False`). If `confReadN`
  implements timeout by itself, set it to `True`.
* TCP closing is now treaated as `ConnectionIsClosed` instead of
  `ConnectionIsTimeout`.
* GOAWAY now contains a right last streamd ID.

## 5.3.10

* Introducing closure.
  [#157](https://github.com/kazu-yamamoto/http2/pull/157)

## 5.3.9

* Using `ThreadManager` of `time-manager`.

## 5.3.8

* `forkManagedTimeout` ensures that only one asynchronous exception is
  thrown. Fixing the thread leak via `Weak ThreadId` and `modifyTVar'`.
  [#156](https://github.com/kazu-yamamoto/http2/pull/156)

## 5.3.7

* Using `withHandle` of time-manager.
* Getting `Handle` for each thread.
* Providing allocSimpleConfig' to enable customizing WAI tiemout manager.
* Monitor option (-m) for h2c-client and h2c-server.

## 5.3.6

* Making `runIO` friendly with the new synchronism mechanism.
  [#152](https://github.com/kazu-yamamoto/http2/pull/152)
* Re-throwing asynchronous exceptions to prevent thread leak.
* Simplifying the synchronism mechanism between workers and the sender.
  [#148](https://github.com/kazu-yamamoto/http2/pull/148)

## 5.3.5

* Using `http-semantics` v0.3.
* Deprecating `numberOfWorkers`.
* Removing `unliftio`.
* Avoid `undefined` in client.
  [#146](https://github.com/kazu-yamamoto/http2/pull/146)

## 5.3.4

* Support stream cancellation
  [#142](https://github.com/kazu-yamamoto/http2/pull/142)

## 5.3.3

* Enclosing IPv6 literal authority with square brackets.
  [#143](https://github.com/kazu-yamamoto/http2/pull/143)

## 5.3.2

* Avoid unnecessary empty data frames at end of stream
  [#140](https://github.com/kazu-yamamoto/http2/pull/140)
* Removing unnecessary API from ServerIO

## 5.3.1

* Fix treatment of async exceptions
  [#138](https://github.com/kazu-yamamoto/http2/pull/138)
* Avoid race condition
  [#137](https://github.com/kazu-yamamoto/http2/pull/137)

## 5.3.0

* New server architecture: spawning worker on demand instead of the
  worker pool. This reduce huge numbers of threads for streaming into
  only 2. No API changes but workers do not terminate quicly. Rather
  workers collaborate with the sender after queuing a response and
  finish after all response data are sent.
* All threads are labeled with `labelThread`. You can see them by
  `listThreads` if necessary.

## 5.2.6

* Recover rxflow on closing.
  [#126](https://github.com/kazu-yamamoto/http2/pull/126)
* Fixing ClientSpec for stream errors.
* Allowing negative window. (h2spec http2/6.9.2)
* Update for latest http-semantics
  [#122](https://github.com/kazu-yamamoto/http2/pull/124)

## 5.2.5

* Setting peer initial window size properly.
  [#123](https://github.com/kazu-yamamoto/http2/pull/123)

## 5.2.4

* Update for latest http-semantics
  [#122](https://github.com/kazu-yamamoto/http2/pull/122)
* Measuring performance concurrently for h2c-client

## 5.2.3

* Update for latest http-semantics
  [#120](https://github.com/kazu-yamamoto/http2/pull/120)
* Enable containers 0.7 (ghc 9.10)
  [#117](https://github.com/kazu-yamamoto/http2/pull/117)

## 5.2.2

* Mark final chunk as final
  [#116](https://github.com/kazu-yamamoto/http2/pull/116)

## 5.2.1

* Using time-manager v0.1.0.
  [#115](https://github.com/kazu-yamamoto/http2/pull/115)

## 5.2.0

* Using http-semantics
  [#114](https://github.com/kazu-yamamoto/http2/pull/114)
* `Header` of `http-types` should be used as high-level header.
* `TokenHeader` of `http-semantics` should be used as low-level header.
* Breaking change: `encodeHeader` takes `Header` of `http-types`.
* Breaking change: `decodeHeader` returns `Header` of `http-types`.
* Breaking change: `HeaderName` as `ByteString` is removed.

## 5.1.4

* Using network-control v0.1.

## 5.1.3

* Defining SendRequest type synonym.
  [#111](https://github.com/kazu-yamamoto/http2/pull/111)

## 5.1.2

* Make ping rate limit configurable
  [#108](https://github.com/kazu-yamamoto/http2/pull/108)

## 5.1.1

* Deal with RST_STREAM in HalfClosedLocal state
  [#107](https://github.com/kazu-yamamoto/http2/pull/107)

## 5.1.0

* Drop frames after reset
  [#106](https://github.com/kazu-yamamoto/http2/pull/106)
* BREAKING CHANGE: Use String for Authority
  [#105](https://github.com/kazu-yamamoto/http2/pull/105)
* Properly close streams
  [#104](https://github.com/kazu-yamamoto/http2/pull/104)

## 5.0.1

* Allowing bytestring 0.12.

## 5.0.0

* Using the network-control package.
* The limits of resources can be specified in ServerConfig and ClientConfig.
* Open streams based on peer's MaxStreams.
* Rejecting Data if it is over the receiving limit.
* Informing MaxStreams properly.
* Informing WindowUpdate properly.
* New API: Server.Internal.runIO and Client.Internal.runIO.

## 4.2.2

* Adding rate limit for RST_STREAM to work around CVE-2023-44487.
  [#94](https://github.com/kazu-yamamoto/http2/pull/94)

## 4.2.1

* This version is identical to v4.2.0 by accident.

## 4.2.0

* Treating HALF_CLOSED_LOCAL correctly.
  [#90](https://github.com/kazu-yamamoto/http2/pull/90)
* Ensuring that GOAWAY is sent after DATA in the client side.
  [#89](https://github.com/kazu-yamamoto/http2/pull/90)
* Test uses a random port instead of 8080.
* Breaking change: adding two optional `SockAddr`s to `Config` to be copied into `Aux`.
* Close all streams on termination.
  [#83](https://github.com/kazu-yamamoto/http2/pull/83)
* Introducing `OutBodyStreamingUnmask`
  [#80](https://github.com/kazu-yamamoto/http2/pull/80)
* Introducing `KilledByHttp2ThreadManager` instead of `ThreadKilled`.
  [#79](https://github.com/kazu-yamamoto/http2/pull/79)
  [#81](https://github.com/kazu-yamamoto/http2/pull/81)
  [#82](https://github.com/kazu-yamamoto/http2/pull/82)
* Handle RST_STREAM with NO_ERROR.
  [#78](https://github.com/kazu-yamamoto/http2/pull/78)
* Internal changes:
  [#74](https://github.com/kazu-yamamoto/http2/pull/74)
* Breaking change: `Client` is generalized into `(forall b. Request -> (Response -> IO b) -> IO b) -> IO a`. The `RankNTypes` language extension is required.
  [#72](https://github.com/kazu-yamamoto/http2/pull/72)

## 4.1.3

* Using crypton instead of cryptonite.

## 4.1.2

* Removing the race of frameSender and frameReceiver in the server side.
  This fixes the loss of RST_Stream and TLS bad MAC error.
  [#67](https://github.com/kazu-yamamoto/http2/pull/67)

## 4.1.1

* Fixing memory-blow-up due to no flow control.
  [#62](https://github.com/kazu-yamamoto/http2/issues/62)
  [#66](https://github.com/kazu-yamamoto/http2/issues/66)

## 4.1.0

* Implementing streaming from the client side.
  [#41](https://github.com/kazu-yamamoto/http2/pull/41)
* Making use of SettingsMaxFrameSize
  [#44](https://github.com/kazu-yamamoto/http2/pull/44)
  [#57](https://github.com/kazu-yamamoto/http2/pull/57)
* Disabling flow control
  [#55](https://github.com/kazu-yamamoto/http2/pull/55)
* Fixing buffer overrun by trailers
  [#52](https://github.com/kazu-yamamoto/http2/pull/52)
* Proper use of settings
* Breaking change: the data structure of `Next` was changed.
  The `http3` package is influenced.

## 4.0.0

* Breaking change: `HTTP2Error` is redefined.
* Breaking change: `FrameTypeId`, `SettingsKeyId` and `ErrorCodeId` are removed.
  Use `FrameType`, `SettingsKey` and `ErrorCode` instead.
* A client can receive a concrete `HTTP2Error`.
* Catching up RFC 9113. Host: and :authority cannot disagree.
* Breaking change: `Network.HTTP2` and `Network.HTTP2.Priority` are removed.
* Breaking change: obsoleted stuff are removed.

## 3.0.3

* Return correct status messages in HTTP2 client
  [#31](https://github.com/kazu-yamamoto/http2/pull/31)
* Follow changes in Aeson 2
  [#32](https://github.com/kazu-yamamoto/http2/pull/32)
* Make sure connection preface is always sent first
  [#33](https://github.com/kazu-yamamoto/http2/pull/33)
* Avoid empty data
  [#34](https://github.com/kazu-yamamoto/http2/pull/34)

## 3.0.2

* Skip inserting entries that do not fit in the encoding table
  [#28](https://github.com/kazu-yamamoto/http2/pull/28)

## 3.0.1

* Including a necessary file for testing.

## 3.0.0

* DOS preventions.
* Providing Network.HTTP.Client.
* `Internal` modules are exported.
* Dropping the priority feature from Network.HTTP.Server.
* `Network.HTTP2.Priority` is deprecated.
* `Network.HTTP2` module is deprecated. Use `Network.HTTP2.Frame` instead.
* Adding some tokens.

## 2.0.6

* Dropping support of GHC 7.x

## 2.0.5

* Passing the correct request

## 2.0.4

* Freeing dynamic tables.

## 2.0.3

* Using shutdown instead of close in the example. This is important to
  send GOAWAY properly.

## 2.0.2

* Bug fix of flush limit.

## 2.0.1

* Bug fix for defaultReadN.
* Providing allocSimpleConfig and freeSimpleConfig.
* Deprecating makeSimpleConfig.

## 2.0.0

* Providing Network.HTTP.Server.

## 1.6.5

* Deny shrink of dynamic table to zero size
  [#17](https://github.com/kazu-yamamoto/http2/pull/17)

## 1.6.4

* checkFrameHeader for FrameHeaders.
  [#15](https://github.com/kazu-yamamoto/http2/pull/15)

## 1.6.3

* Fixing two bugs of HPACK pointed out by h2spec v2.

## 1.6.2

* Improving the performance of HPACK.
* Huffman encoding is now based on H2O's one.

## 1.6.1

* Improving the performance of HPACK.

## 1.6.0

* Reverse indices of HPACK are now based on tokens.
* New APIs: encodeTokenHeader and decodeTokenHeader.
* Deleted API: encodeHeaderBuffer -- use encodeTokenHeader instead.
* New module: Network.HPACK.Token

## 1.5.4

* Fixing a bug due to misuse of memcpy(). (#8)

## 1.5.3

* Adding debug information.

## 1.5.2

* Minor optimization for HPACK.

## 1.5.1

* Adding a missing file for testing.

## 1.5.0

* New API for HPACK. HPACK is much faster than 1.4.x (roughly x3.2).
  The default encoding is now Linear instead of LinearH.

## 1.4.5

* Removing zero reset from priority queues.

## 1.4.4

* Fixing a bug of reverse index.

## 1.4.3

* Priority benchmark is now external information versions.
* Using proper baseDeficit for deletion.

## 1.4.2

* Test files are now self-contained.

## 1.4.1

* The reverse indices for static and dynamic are combined for performance.

## 1.4.0

* Providing dequeueSTM, isEmpty and isEmptySTM. Users can compose
  their own control queue with dequeueSTM and isEmptySTM.

* Removing enqueueControl: it appeared that PriorityTree is not
  suitable for control frames. 　For example, the dependency of all
  control frames is stream 0.  So, PSQ does not contain multiple
  control frames at the same time.  We removed enqueueControl. Users
  should prepare a queue for control frames by themselves.

## 1.3.1

* Defining IllegalTableSizeUpdate.

## 1.3.0

* APIs `Network.HTTP2.Priority` are changed again. `Precedence` is introduced.

## 1.2.0

* APIs of `Network.HTTP2.Priority` are changed. `delete` is provided. Internal data structure is changed from random skew heap to priority search queue.
