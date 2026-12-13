import { isAbsolute } from 'node:path'
import { pathToFileURL } from 'node:url'

// MathJax conversion: TeX fragments to MathML or SVG.
//
// MathJax is loaded on the first call, so a run that only highlights code
// never pays for its start-up.

let mathjaxPromise = null
let queue = Promise.resolve()

// `ui/safe` filters the HTML attributes that TeX macros can inject.  Without
// it, the `html` extension (auto-loaded on demand) lets `\href{javascript:...}`
// and friends through unfiltered.
// Wrap `loader.require' with `pathToFileURL' for absolute paths: MathJax 4.1
// passes raw Windows paths (`C:/...') to `import()', which Node ESM rejects.
const mathjax = () => mathjaxPromise ??= (async () => {
    const MathJax = (await import('mathjax')).default
    await MathJax.init({
        loader: {
            load: ['input/tex', 'output/svg', 'ui/safe'],
            // Reject initialization with the original loader error so the
            // caller can report the missing component and retry later.
            failed: (err) => { throw err },
            require: (file) => import(
                isAbsolute(file) ? pathToFileURL(file).href : file),
        },
        tex: {
            packages: { '[-]': ['noundefined'] },
        },
        output: {
            linebreaks: { inline: false },
        },
    })
    return MathJax
})().catch(err => {
    mathjaxPromise = null
    throw err
})

// Share the lazy MathJax runtime while rendering one document at a time.
const runSerialized = (fn) => {
    const next = queue.then(async () => fn(await mathjax()))
    queue = next.catch(() => {})
    return next
}

// MathJax 4 tags every node with `data-latex`, declares the namespace, and
// pretty-prints.  None of that is wanted in the exported HTML, so strip it and
// collapse the tree onto one line.  Attribute values are escaped, so neither
// `"` nor `>` can occur inside them.
export const stripNoise = (mml) => mml
    .replace(/\s+data-latex(?:-item)?="[^"]*"/g, '')
    .replace(/\s+xmlns="[^"]*"/g, '')
    .replace(/\s+display="inline"/g, '')
    .replace(/>\s+</g, '><')
    .trim()

export const escapeAttr = (s) => s
    .replace(/&/g, '&amp;')
    .replace(/"/g, '&quot;')
    .replace(/</g, '&lt;')

// MathJax wraps the SVG in a non-standard <mjx-container>, which would fail HTML
// validation, so keep only the <svg>.  Drop the `data-latex` annotations and
// give the image an accessible name.  Display math gets a phrasing wrapper
// (`.math-display'), so it stays valid inside a <p>.
function svgMarkup(adaptor, node, tex, isDisplay) {
    const label = escapeAttr(tex.replace(/\s+/g, ' ').trim())
    const svg = adaptor.outerHTML(node)
        .replace(/^<mjx-container\b[^>]*>/, '')
        .replace(/<\/mjx-container>$/, '')
        .replace(/\s+data-latex(?:-item)?="[^"]*"/g, '')
        .replace(/^<svg /, () => `<svg aria-label="${label}" `)
    return isDisplay ? `<span class="math-display">${svg}</span>` : svg
}

// Browsers implement MathML Core table rows.  Keep the equation target
// and visible tag in an ordinary end cell instead of MathML 3's mlabeledtr.
function numberedMathML(root, factory, startup) {
    root.walkTree(table => {
        if (table.kind !== 'mtable' ||
            !table.childNodes.some(row => row.kind === 'mlabeledtr')) return
        const left = table.attributes.get('side') === 'left'
        for (const row of [...table.childNodes]) {
            const labeled = row.kind === 'mlabeledtr'
            const cells = [...row.childNodes]
            const label = labeled ? cells.shift() : factory.create('mtd')
            if (left) cells.unshift(label)
            else cells.push(label)
            table.replaceChild(factory.create('mtr', row.attributes.getAllAttributes(), cells), row)
        }
    })
    return stripNoise(startup.toMML(root))
}

function referenceLink(item, source) {
    let href
    let label = ''
    item.root.walkTree(node => {
        href ??= node.attributes?.get('href')
        if (node.isToken) label += node.getText()
    })
    if (!href || href === '#') throw new Error(`${source}: unresolved reference ${item.math}`)
    return `<a href="${escapeAttr(href)}">${escapeAttr(label)}</a>`
}

const SVG_HEAD = `<style>
.math-display { display: block; text-align: center; margin: 1em 0; overflow-x: auto; padding: 0.25em 0; }
</style>
`

const MATHML_HEAD = `<style>
math[display="block"] { text-align: center; margin: 1em 0; overflow-x: auto; padding: 0.25em 0; }
</style>
`

// MathDocument compiles in reading order and revisits forward references.
// Each request owns its input jax (including macros, tags and error state).
export const renderMathDocument = ({ format, preamble, entries }) => runSerialized(async (jax) => {
    if (format !== 'svg' && format !== 'mathml') throw new Error('Invalid math format')
    const { startup } = jax
    let failure
    let active
    const input = new startup.constructors.tex({
        ...jax.config.tex,
        tags: 'ams',
        formatError(texJax, err) {
            failure ??= new Error(`${sources.get(active)}: ${err.message}`)
            return texJax.formatError(err)
        },
    })
    const sources = new Map()
    input.preFilters.add(({ math }) => { active = math })
    // An empty label id is normal on the first pass for a forward ref.
    // On the reference-update pass all equation labels are already known.
    const tags = input.parseOptions.tags
    const formatUrl = tags.formatUrl.bind(tags)
    tags.formatUrl = (id, base) => {
        if (!id && tags.refUpdate) {
            failure ??= new Error(`${sources.get(active)}: unresolved equation reference in ${active.math}`)
        }
        return formatUrl(id, base)
    }
    const actions = { find: [], update: [], styles: [] }
    if (format === 'mathml') Object.assign(actions, { metrics: [], typeset: [] })
    const doc = startup.mathjax.document('', {
        ...jax.config.options,
        InputJax: input,
        OutputJax: startup.getOutputJax(),
        renderActions: actions,
    })
    const adaptor = startup.adaptor
    function add(tex, display, source) {
        const node = adaptor.text(tex)
        adaptor.append(adaptor.body(doc.document), adaptor.node('p', {}, [node]))
        const item = new doc.options.MathItem(tex, input, display,
            { node, n: 0, delim: '' }, { node, n: tex.length, delim: '' })
        sources.set(item, source)
        doc.math.push(item)
        return item
    }
    if (preamble) add(preamble, false, '#+HTML_LATEX preamble')
    const items = entries.map(({ tex, display, line }) =>
        add(tex, display, line ? `formula at line ${line}` : tex))
    await doc.renderPromise()
    if (failure) throw failure
    const hasDisplay = items.some((item, index) =>
        !entries[index].reference && item.display)
    const head = hasDisplay ? (format === 'mathml' ? MATHML_HEAD : SVG_HEAD) : ''
    const rendered = items.map((item, index) => {
        if (entries[index].reference) return referenceLink(item, sources.get(item))
        return format === 'mathml' ? numberedMathML(item.root, input.mmlFactory, startup)
            : svgMarkup(adaptor, item.typesetRoot, item.math, item.display)
    })
    return { items: rendered, head }
})
