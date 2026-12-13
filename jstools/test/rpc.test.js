import { test } from 'node:test'
import assert from 'node:assert/strict'
import { spawnSync } from 'node:child_process'

import { frame, createParser } from '../lib/rpc.js'

test('console diagnostics stay on stderr and leave stdout ready for RPC', () => {
    const request = { jsonrpc: '2.0', id: 1, method: 'echo', params: { text: '中' } }
    const child = spawnSync(process.execPath, ['--input-type=module', '--eval', `
        await import('./index.js')
        console.log('engine diagnostic')
    `], {
        cwd: new URL('../', import.meta.url),
        input: frame(JSON.stringify(request)),
        encoding: 'utf8',
        timeout: 10000,
    })
    assert.ifError(child.error)
    assert.equal(child.status, 0, child.stderr)
    assert.match(child.stderr, /engine diagnostic/)
    const response = /^Content-Length: (\d+)\r\n\r\n(.*)$/s.exec(child.stdout)
    assert.ok(response, child.stdout)
    assert.equal(Number(response[1]), Buffer.byteLength(response[2]))
    assert.deepEqual(JSON.parse(response[2]), { jsonrpc: '2.0', id: 1, result: '中' })
})

test('frame counts UTF-8 bytes, not characters', () => {
    assert.equal(frame('{}'), 'Content-Length: 2\r\n\r\n{}')
    assert.equal(frame('"é中"'), 'Content-Length: 7\r\n\r\n"é中"')
})

const collect = () => {
    const seen = []
    return { seen, feed: createParser((m) => seen.push(m)) }
}

test('a message split at every byte is still parsed once', () => {
    const { seen, feed } = collect()
    const bytes = Buffer.from(frame('{"a":"é中"}'))
    for (const b of bytes) feed(Buffer.from([b]))
    assert.deepEqual(seen, ['{"a":"é中"}'])
})

test('several messages in one chunk, and a partial one kept', () => {
    const { seen, feed } = collect()
    const two = frame('1') + frame('22')
    const third = frame('333')
    feed(Buffer.from(two + third.slice(0, 5)))
    assert.deepEqual(seen, ['1', '22'])
    feed(Buffer.from(third.slice(5)))
    assert.deepEqual(seen, ['1', '22', '333'])
})

test('a header without Content-Length is skipped', () => {
    const { seen, feed } = collect()
    feed(Buffer.from('X-Junk: 1\r\n\r\n' + frame('ok')))
    assert.deepEqual(seen, ['ok'])
})
