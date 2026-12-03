// Browser APIs the web client uses that inty's built-in DOM declarations
// leave out, and the vendored xterm.js. Declarations only: nothing here runs.

// An element: inty's (its stdlib/dom.d.js at the pinned revision, see
// typecheck.sh) with what its later revisions add, which the tree library's
// DOM backend reads: `isContentEditable`, and `scrollIntoView`'s options.
// Drop it when the pin moves past them.
/** type Element<T> = {
    value: String, textContent: String, innerHTML: String, outerHTML: String,
    className: String, id: String, hidden: Boolean, disabled: Boolean,
    checked: Boolean, autofocus: Boolean, loading: String, tabIndex: Number,
    offsetWidth: Number, offsetHeight: Number, offsetTop: Number, offsetLeft: Number,
    scrollWidth: Number, scrollHeight: Number, scrollTop: Number, scrollLeft: Number,
    clientWidth: Number, clientHeight: Number, nodeName: String, tagName: String,
    onclick: (DomEvent<T>) => Undefined, oninput: (DomEvent<T>) => Undefined, onchange: (DomEvent<T>) => Undefined,
    onkeydown: (DomEvent<T>) => Undefined, onkeyup: (DomEvent<T>) => Undefined,
    onsubmit: (DomEvent<T>) => Undefined, onload: (DomEvent<T>) => Undefined,
    onmousedown: (DomEvent<T>) => Undefined, onmouseup: (DomEvent<T>) => Undefined,
    onmousemove: (DomEvent<T>) => Undefined, onmouseenter: (DomEvent<T>) => Undefined,
    onmouseleave: (DomEvent<T>) => Undefined, ondblclick: (DomEvent<T>) => Undefined,
    oncontextmenu: (DomEvent<T>) => Undefined, onwheel: (DomEvent<T>) => Undefined,
    onfocus: (DomEvent<T>) => Undefined, onblur: (DomEvent<T>) => Undefined,
    onscroll: (DomEvent<T>) => Undefined,
    dataset: Dict<String>,
    classList: {
        add: (String) => Undefined, remove: (String) => Undefined,
        toggle: (String) => Boolean, contains: (String) => Boolean,
        replace: (String, String) => Boolean
    },
    setAttribute: (String, String) => Undefined,
    getAttribute: (String) => String | Null,
    hasAttribute: (String) => Boolean,
    removeAttribute: (String) => Undefined,
    toggleAttribute: (String) => Boolean,
    addEventListener: (String, (DomEvent<T>) => Undefined, options?: ListenerOptions | Boolean) => Undefined,
    removeEventListener: (String, (DomEvent<T>) => Undefined, options?: ListenerOptions | Boolean) => Undefined,
    dispatchEvent: (T) => Boolean,
    querySelector: (String) => T | Null,
    querySelectorAll: (String) => T[],
    closest: (String) => T | Null,
    matches: (String) => Boolean,
    contains: (T) => Boolean,
    cloneNode: (Boolean) => T,
    appendChild: (T) => T,
    removeChild: (T) => T,
    replaceChild: (T, T) => T,
    insertBefore: (T, T) => T,
    // Any number of nodes: inty has no variadic function type, so up to
    // eight, as `console.log` takes up to five (a spread,
    // `el.append(...nodes)`, is one argument of the array's element
    // type). JavaScript also takes strings (as text nodes); a parameter
    // `T | String` doesn't yet take an element whose type a call hasn't
    // pinned down, so they are left out.
    before: (a?: T, b?: T, c?: T, d?: T,
        e?: T, f?: T, g?: T, h?: T) => Undefined,
    after: (a?: T, b?: T, c?: T, d?: T,
        e?: T, f?: T, g?: T, h?: T) => Undefined,
    append: (a?: T, b?: T, c?: T, d?: T,
        e?: T, f?: T, g?: T, h?: T) => Undefined,
    prepend: (a?: T, b?: T, c?: T, d?: T,
        e?: T, f?: T, g?: T, h?: T) => Undefined,
    remove: () => Undefined, replaceWith: (T) => Undefined,
    getBoundingClientRect: () => DOMRect,
    getClientRects: () => DOMRect[],
    scrollIntoView: (options?: Boolean | {behavior?: String, block?: String, inline?: String}) => Undefined,
    isContentEditable: Boolean,
    focus: (options?: {preventScroll?: Boolean, focusVisible?: Boolean}) => Undefined,
    blur: () => Undefined,
    click: () => Undefined,
    submit: () => Undefined, requestSubmit: () => Undefined, reset: () => Undefined,
    showModal: () => Undefined, show: () => Undefined, close: () => Undefined,
    open: Boolean,
    children: T[], parentElement: T | Null, parentNode: T | Null,
    childNodes: T[], firstChild: T | Null, lastChild: T | Null,
    nextSibling: T | Null, previousSibling: T | Null,
    nodeType: Number, nodeValue: String | Null, isConnected: Boolean,
    offsetParent: T | Null,
    // Called with no children (to clear the element), or the new ones,
    // as `append` (`el.replaceChildren(...nodes)`).
    replaceChildren: (a?: T, b?: T, c?: T, d?: T,
        e?: T, f?: T, g?: T, h?: T) => Undefined,
    firstElementChild: T | Null, lastElementChild: T | Null,
    nextElementSibling: T | Null, previousElementSibling: T | Null,
    style: CSSStyleDeclaration,
    form: T | Null,
    getRootNode: ({composed: Boolean}) => T,
    compareDocumentPosition: (T) => Number,
    async: Boolean,
    nonce: String,
    src: String,
    defer: Boolean
    ,
    width: Number, height: Number,
    getContext: (String) => CanvasRenderingContext2D<T> | Null,
    toDataURL: () => String,
    setPointerCapture: (Number) => Undefined, releasePointerCapture: (Number) => Undefined,
    hasPointerCapture: (Number) => Boolean,
    scrollBy: (Number, Number) => Undefined, scrollTo: (Number, Number) => Undefined,
    select: () => Undefined,
    selectionStart: Number, selectionEnd: Number,
    files: {length: Number, item: (Number) => {name: String, size: Number, type: String, lastModified: Number, text: () => Promise<String>} | Null},
    play: () => Promise<Undefined>, pause: () => Undefined, currentTime: Number, paused: Boolean,
    title: String, placeholder: String, type: String, name: String, href: String,
    draggable: Boolean, contentEditable: String
} */

// The document: inty's, with `createElementNS` (the tree library's DOM
// backend makes SVG elements with it).
/** const document: <T>{
        getElementById: (String) => Element<T> | Null,
        createElement: (String) => Element<T>,
        createElementNS: (namespace: String, name: String) => Element<T>,
        createDocumentFragment: () => T,
        createTextNode: (String) => T,
        createRange: () => Range<T>,
        getSelection: () => Selection<T> | Null,
        elementFromPoint: (Number, Number) => T | Null,
        caretPositionFromPoint: (Number, Number) => {offsetNode: T, offset: Number} | Null,
        caretRangeFromPoint: (Number, Number) => Range<T> | Null,
        hidden: Boolean,
        hasFocus: () => Boolean,
        visibilityState: String,
        fonts: {ready: Promise<{status: String}>},
        querySelector: (String) => T | Null,
        querySelectorAll: (String) => T[],
        addEventListener: (String, (DomEvent<T>) => Undefined, options?: ListenerOptions | Boolean) => Undefined,
        removeEventListener: (String, (DomEvent<T>) => Undefined, options?: ListenerOptions | Boolean) => Undefined,
        dispatchEvent: (T) => Boolean,
        head: T,
        body: T,
        documentElement: T,
        activeElement: T | Null,
        title: String,
        cookie: String,
        location: Location
    } */
const document;

// The pointer event the tree library's touch gestures dispatch.
/** const PointerEvent: <T>(type: String, init: {
 *   clientX: Number,
 *   clientY: Number,
 *   pointerId: Number,
 *   pointerType: String,
 * }) => DomEvent<T> */
const PointerEvent;

// Server-Sent Events.
/** type EventSource = {
 *   onmessage: ({data: String}) => Undefined,
 *   onerror: ({type: String}) => Undefined,
 *   close: () => Undefined,
 * } */
/** const EventSource: new (url: String) => EventSource */
const EventSource;

// The window's size in CSS pixels.
/** const innerWidth: Number */
const innerWidth;
/** const innerHeight: Number */
const innerHeight;

// The vendored xterm.js (vendor/xterm.js, its fit addon): what the
// terminal panel uses of it. `E` is the element it opens in.
/** type XtermTheme = {
 *   background: String,
 *   foreground: String,
 *   cursor: String,
 *   selectionBackground: String,
 * } */
/** type XtermOptions = {
 *   fontFamily: String,
 *   fontSize: Number,
 *   cursorBlink: Boolean,
 *   allowProposedApi: Boolean,
 *   scrollback: Number,
 *   theme: XtermTheme,
 *   minimumContrastRatio: Number,
 * } */
/** type XtermFit = {fit: () => Undefined} */
/** type Xterm<E, K> = {
 *   options: XtermOptions,
 *   open: (E) => Undefined,
 *   write: (String | Uint8Array) => Undefined,
 *   focus: () => Undefined,
 *   dispose: () => Undefined,
 *   loadAddon: (XtermFit) => Undefined,
 *   onData: ((String) => Undefined) => Undefined,
 *   onBinary: ((String) => Undefined) => Undefined,
 *   onResize: (({cols: Number, rows: Number}) => Undefined) => Undefined,
 *   onTitleChange: ((String) => Undefined) => Undefined,
 *   attachCustomKeyEventHandler: ((K) => Boolean) => Undefined,
 * } */
/** const Terminal: <E, K>new (options: XtermOptions) => Xterm<E, K> */
const Terminal;
/** const FitAddon: {FitAddon: new () => XtermFit} */
const FitAddon;
