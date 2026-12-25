-- | The HTTP manager every download and upload goes through, its requests
-- and connections routed as upstream's curl routes them for the proxy
-- variables of the environment ("Nix.Http.Proxy"), made as curl makes
-- them, and given up on when curl gives up ("Nix.Http.Timeout").
--
-- The routing is upstream's at each hop of a transfer, a redirect
-- included, through http-client's public hooks: the request is given its
-- HTTP proxy, and its credentials as @Proxy-Authorization@, which
-- http-client sends on the @CONNECT@ of an @https@ URL, and a connection
-- to a host a SOCKS proxy reaches is made through it, with the SOCKS4,
-- SOCKS4a or SOCKS5 exchange curl makes, the TLS of an @https@ URL on
-- top.  nova-nix offers a SOCKS5 proxy no
-- GSS-API, which upstream's libcurl offers when it links a GSS-API
-- library, as nixpkgs builds it, so a proxy that requires GSS-API
-- refuses nova-nix.  A failed SOCKS exchange is an
-- 'Control.Exception.IOException' naming the proxy and curl's words for
-- the failure, which http-client raises as the connection's failure, so
-- it is retried as upstream retries one; so is a Unix socket's path too
-- long for the system's socket address, which curl refuses before it
-- connects.  A refused proxy fails the request before it connects
-- ('Nix.Http.Proxy.ProxyRefusal').  A request given a proxy's credentials
-- redacts them when it is shown.
--
-- Every connection is made here, on a socket opened here: to a host's
-- addresses as curl's happy eyeballs tries them, each attempt on a thread
-- of its own, the first to connect taken and every other ended, closing
-- its own socket, and waited for; and the TLS of an @https@ URL, through
-- an HTTP proxy's tunnel or not, by the tls package over the socket, with
-- the system's certificates, as http-client-tls makes it through the
-- connection package.
--
-- A transfer reads the variables as it starts, as curl does, and goes
-- through a manager for them and for its timeouts, of the ones the
-- process keeps: http-client fixes a manager's connections when it makes
-- the manager and hands them no request, so a connection's timeouts are
-- its manager's.  The managers most recently used are kept, so the
-- connections of transfers that share both are pooled; a manager no
-- longer kept is freed, with its connections, once the last transfer
-- through it has ended, so no value a daemon's client sets grows the
-- process.  Every manager shares one TLS configuration, the system's
-- certificates read once.
--
-- Each connection is made within the connect timeout and then watched
-- for the stall timeout, in place of http-client's own wait for a
-- response to begin, which a manager here does not set.  A connect the
-- system gives up on for its time, before the connect timeout has run
-- out, fails as curl's does, as a timeout.  Each call of the system on a
-- connection's socket is a wait the stall timeout bounds, its bytes
-- counted as it returns, as curl counts each of its sends and receives;
-- a stall once a response's status line has been read fails by that
-- status, as upstream's does.  An exchange on a pooled connection starts
-- its speed check afresh, as each of curl's requests does: an exchange is
-- the writing of a request and the reading of its response, so a write
-- that follows a read starts the next one.  A connection whose read or
-- write failed, ran out of time or was interrupted is closed as curl
-- closes an aborted transfer's, without TLS's goodbye, which a peer that
-- stopped reading would hold up.
--
-- A wait that runs out of time is ended where it waits, by the thread
-- waiting, and no other thread acts on its socket: nothing but the
-- connection, or the attempt that opened it, closes a socket, so none is
-- closed twice, or under a wait, or by its handle once the system has
-- given the handle to another socket.  Every call of the system on a
-- socket is one an interrupt ends where it waits, Windows' among them,
-- through network's calls a caller can give up on.  On Windows network
-- ends such a call by cancelling it from a thread of its own, which needs
-- the threaded runtime: in a program not linked with @-threaded@ a
-- transfer's call blocks every other thread, and every transfer with it.
-- A name's resolution, a foreign call, cannot be ended, so a connection
-- still resolving when its time runs out fails once the resolver answers.
--
-- Each socket a connection is made on is marked so that no program this
-- process starts inherits it, as upstream's file transfer marks each of
-- curl's as curl opens it, before it connects.  The setting a TLS
-- connection through an HTTP proxy is made by is named by http-client's
-- internal module alone, which http-client-tls sets it through.  A socket
-- that cannot be marked fails its connection, as a t'UnmarkedSocket', and
-- the transfer is not retried.
module Nix.Http.Manager
  ( transferManager,
    connectionsPerHost,
    routeRequest,
    UnmarkedSocket (..),
  )
where

import Nix.Http.Manager.Internal (UnmarkedSocket (..), connectionsPerHost, routeRequest, transferManager)
