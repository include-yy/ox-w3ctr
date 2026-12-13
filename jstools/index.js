// ox-w3ctr JSON-RPC helper.
//
// JSON-RPC 2.0 over stdin/stdout, framed with `Content-Length: <bytes>\r\n\r\n`
// (the framing `jsonrpc.el` reads and writes; see lib/rpc.js).  The Emacs side
// starts this process once and reuses it for a whole export; it exits when
// stdin closes, or by itself once idle.
//
// Methods used by ox-w3ctr: `renderMathDocument' and
// `highlight' / `highlightLanguages' (lib/highlight.js).  `echo' and `add' are
// for manual testing.  Each library is loaded on its first call.

import { Console } from 'node:console'
import { stdin, stdout, stderr } from 'node:process'

import { JSONRPCServer } from 'json-rpc-2.0'
import { Command } from 'commander'

import { frame, createParser } from './lib/rpc.js'
import { renderMathDocument } from './lib/math.js'
import { highlight, highlightLanguages } from './lib/highlight.js'

// Reserve stdout for framed replies, including during lazy engine startup.
globalThis.console = new Console(stderr, stderr)

// ---------------------------------------------------------------------------
// Command line
// ---------------------------------------------------------------------------

const program = new Command()
program.option('--timeout <ms>', 'exit after this long without a request', '30000')
program.parse(process.argv)

const idleTimeout = Number(program.opts().timeout) || 30000

// ---------------------------------------------------------------------------
// Idle watchdog
//
// The process lives as long as Emacs keeps talking to it.  If Emacs dies
// without closing us, leave after `idleTimeout` ms with no request.
// ---------------------------------------------------------------------------

let idleTimer = null
const touch = () => {
    clearTimeout(idleTimer)
    idleTimer = setTimeout(() => process.exit(0), idleTimeout)
}
touch()

// ---------------------------------------------------------------------------
// RPC
// ---------------------------------------------------------------------------

// Request errors already reach Emacs in the JSON-RPC response.
const server = new JSONRPCServer({ errorListener: () => {} })

server.addMethod('renderMathDocument', renderMathDocument)
server.addMethod('highlight', highlight)
server.addMethod('highlightLanguages', highlightLanguages)
server.addMethod('echo', ({ text }) => text)
server.addMethod('add', ([a, b]) => a + b)

let inFlight = 0
const respond = async (message) => {
    inFlight++
    clearTimeout(idleTimer)
    try {
        const response = await server.receiveJSON(message)
        if (!response) return              // a notification gets no reply
        stdout.write(frame(JSON.stringify(response)))
    } finally {
        if (--inFlight === 0) touch()
    }
}

stdin.on('data', createParser(respond))
// Emacs closed the pipe: nobody is left to answer.
stdin.on('end', () => process.exit(0))
