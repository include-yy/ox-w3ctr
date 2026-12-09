import { test } from 'node:test'
import assert from 'node:assert/strict'
import MathJax from 'mathjax'

import { renderMathDocument } from '../lib/math.js'
import { highlightLanguages, theme } from '../lib/highlight.js'

// This test file starts with both lazy runtimes uninitialized.
test('the next document retries MathJax initialization', async (t) => {
    const failure = new Error('temporary startup failure')
    t.mock.method(MathJax, 'init', () => { throw failure }, { times: 1 })

    const render = () => renderMathDocument({
        format: 'mathml', entries: [{ tex: 'x', display: false }]
    })
    await assert.rejects(render(), err => err === failure)
    const { items: [html] } = await render()
    assert.match(html, /<mi>x<\/mi>/)
})

test('the next request retries Shiki initialization', async () => {
    const colors = theme.tokenColors
    try {
        theme.tokenColors = [null]
        await assert.rejects(highlightLanguages())
    } finally {
        theme.tokenColors = colors
    }
    assert.ok((await highlightLanguages()).languages.includes('python'))
})
