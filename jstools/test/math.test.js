import { test } from 'node:test'
import assert from 'node:assert/strict'

import { stripNoise, escapeAttr, renderMathDocument } from '../lib/math.js'

test('stripNoise and escapeAttr', () => {
    assert.equal(stripNoise('<math xmlns="m" data-latex="x">\n  <mi>x</mi>\n</math>'),
                 '<math><mi>x</mi></math>')
    assert.equal(escapeAttr('a<"&'), 'a&lt;&quot;&amp;')
})

async function renderOne(format, tex, display) {
    const { items, head } = await renderMathDocument({ format, entries: [{ tex, display }] })
    assert.equal(items.length, 1)
    assert.equal(typeof head, 'string')
    return items[0]
}

test('head style is emitted only for documents with display math', async () => {
    const inlineSvg = await renderMathDocument({
        format: 'svg', entries: [{ tex: 'x', display: false }]
    })
    assert.equal(inlineSvg.head, '')
    const displaySvg = await renderMathDocument({
        format: 'svg', entries: [{ tex: 'x', display: true }]
    })
    assert.match(displaySvg.head, /\.math-display\b/)
    const inlineMml = await renderMathDocument({
        format: 'mathml', entries: [{ tex: 'x', display: false }]
    })
    assert.equal(inlineMml.head, '')
    const displayMml = await renderMathDocument({
        format: 'mathml', entries: [{ tex: 'x', display: true }]
    })
    assert.match(displayMml.head, /math\[display="block"\]/)
    // Plain CSS block layout stacks MathML tokens vertically.
    assert.doesNotMatch(displayMml.head, /display\s*:\s*block\s*[;}]/)
})

test('single-entry documents render inline and display math', async () => {
    assert.match(await renderOne('mathml', 'x^2', false), /^<math><msup>/)
    assert.match(await renderOne('mathml', 'x^2', true),
                 /^<math display="block"><msup>/)
    // Inner \(...\) inside an environment must not truncate the environment.
    const env = '\\begin{equation}\\text{if \\(x\\) then } y\\end{equation}'
    const envMml = await renderOne('mathml', env, true)
    assert.match(envMml, /<math display="block">/)
    assert.match(envMml, /then/)
    assert.match(await renderOne('svg', 'x', false),
                 /^<svg aria-label="x" /)
    const svg = await renderOne('svg', 'x', true)
    assert.match(svg, /^<span class="math-display"><svg aria-label="x" /)
    const dollar = await renderOne('svg', String.raw`\text{\$'}`, false)
    assert.ok(dollar.startsWith(String.raw`<svg aria-label="\text{\$'}" `))
    assert.equal(dollar.split('</svg>').length, 2)
    // Inline binary operators stay in one <svg> with no <mjx-break>.
    const inlineOp = await renderOne('svg', 'a + b = c + d', false)
    assert.ok(inlineOp.startsWith('<svg aria-label="a + b = c + d" '))
    assert.equal((inlineOp.match(/<svg\b/g) || []).length, 1)
    assert.doesNotMatch(inlineOp, /<mjx-break\b/)
})

test('invalid TeX leaves the next document usable', async () => {
    await assert.rejects(
        () => renderOne('mathml', '\\undefinedmacro', false),
        /Undefined control sequence \\undefinedmacro/)
    await assert.rejects(
        () => renderOne('svg', '\\frac{1', true),
        /Missing close brace/)
    await assert.rejects(
        () => renderOne('mathml', 'x^2^3', false),
        /Double exponent/)
    // A valid call right after errors must still succeed.
    assert.match(await renderOne('mathml', 'x^2', false), /^<math><msup>/)
    assert.match(await renderOne('svg', 'x^2', false), /^<svg aria-label="x\^2" /)
})

test('concurrent documents isolate macros and recover after a queued error', async () => {
    const completed = []
    const render = (symbol, tex, line) => renderMathDocument({
        format: 'mathml',
        preamble: '\\newcommand{\\docmark}{' + symbol + '}',
        entries: [{ tex, line, display: false }]
    }).finally(() => completed.push(symbol))
    // The first document needs an extension. Later jobs must wait for it.
    const [first, failed, last] = await Promise.allSettled([
        render('A', '\\require{cancel}\\cancel{\\docmark}', 3),
        render('X', '\\frac{1', 7),
        render('B', '\\docmark', 11)
    ])
    assert.equal(first.status, 'fulfilled')
    assert.match(first.value.items[0], /<mi>A<\/mi>/)
    assert.equal(failed.status, 'rejected')
    assert.match(failed.reason.message, /formula at line 7: Missing close brace/)
    assert.equal(last.status, 'fulfilled')
    assert.match(last.value.items[0], /<mi>B<\/mi>/)
    assert.deepEqual(completed, ['A', 'X', 'B'])
})

for (const format of ['mathml', 'svg']) {
    test(`${format}: missing references, duplicate labels and safe attributes`, async () => {
        const render = (...entries) => renderMathDocument({ format, entries })
        for (const tex of [String.raw`\ref{missing}`, String.raw`x=\eqref{missing}`,
            String.raw`\begin{equation}x=\ref{missing}\end{equation}`]) {
            await assert.rejects(render({ tex, line: 7 }), /line 7: unresolved equation reference.*missing/s)
        }
        const equation = { tex: String.raw`\begin{equation}x\label{same}\end{equation}`, display: true }
        await assert.rejects(render(equation, equation), /Label 'same' multiply defined/)
        const { items: [out] } = await render({ tex: String.raw`\class{private-probe}{x}+\href{#}{y}` })
        assert.doesNotMatch(out, /class="private-probe"/)
        assert.match(out, /href="#"/)
    })

    test(`${format}: per-document macros, AMS rows and forward references`, async () => {
        const ref = tex => ({ tex, display: false, reference: true })
        const entries = [
            ref('\\eqref{last}'),
            { tex: String.raw`\begin{align}\docmark &= 1\label{first}\\
                b &= 2\notag\\ c &= 3\tag{A}\label{last}\end{align}`, display: true },
            ref('\\ref{first}'),
        ]
        const render = preamble => renderMathDocument({ format, preamble, entries })
        await assert.rejects(render('\\unknownmacro'), /#\+HTML_LATEX preamble: Undefined control sequence/)
        for (const symbol of ['A', 'B']) {
            const { items: [before, equation, after] } = await render(`\\newcommand{\\docmark}{${symbol}}`)
            for (const [anchor, text] of [[before, '(A)'], [after, '1']]) {
                const match = anchor.match(/^<a href="#([^"]+)">([^<]+)<\/a>$/)
                assert.ok(match)
                assert.equal(match[2], text)
                assert.ok(equation.includes(`id="${decodeURIComponent(match[1])}"`))
            }
            if (format === 'mathml') {
                assert.ok(equation.includes(`<mi>${symbol}</mi>`))
                assert.equal((equation.match(/<mtr>/g) || []).length, 3)
            }
            await assert.rejects(render(''), /Undefined control sequence \\docmark/)
        }
    })
}
