// Copyright 2026 AtomVM contributors
// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

const assert = require('node:assert/strict');
const path = require('node:path');

// Run the generated sidebar and search scripts with just the search input mounted.
const input = Object.assign(new EventTarget(), { dataset: {} });
let destination;
global.window = Object.assign(new EventTarget(), {
    navigator: { userAgent: '' },
    location: { pathname: '/welcome-to-atomvm.html' }
});
global.document = {
    querySelector: selector => selector === 'form.search-bar input' ? input : null,
    getElementById: () => null,
    body: { appendChild() {}, classList: { remove() {} } },
    createElement: () => ({
        setAttribute(name, value) { this[name] = value; },
        getAttribute(name) { return this[name]; },
        click() {
            const event = new Event('click');
            Object.defineProperty(event, 'target', { value: { closest: () => this } });
            window.dispatchEvent(event);
            destination = this.href;
        },
        remove() {}
    })
};
require(path.resolve(process.argv[2]));
window.sidebarNodes = global.sidebarNodes;
require(path.resolve(process.argv[3]));

const { getAutocompleteSuggestions, runFullTextSearch } = window.__avmSearchEngine;
const suggestions = getAutocompleteSuggestions('gpio:init/1', window.sidebarNodes);
for (const platform of ['rp2', 'esp32', 'stm32', 'unix']) {
    const result = suggestions.find(s => s.link === `${platform}-gpio.html#init/1`);
    assert.ok(result.labels.some(l => l.text === `avm_${platform}`));
}

function submit(query, ...keys) {
    destination = undefined;
    input.value = query;
    input.dispatchEvent(new Event('input'));
    for (const key of [...keys, 'Enter']) {
        input.dispatchEvent(Object.assign(new Event('keydown'), { key }));
    }
    return destination;
}
assert.equal(submit('gpio:init/1'), 'search.html?q=gpio%3Ainit%2F1');
assert.equal(submit('gpio:init/1', 'ArrowDown'), suggestions[0].link);
assert.equal(submit('nonexistentxyz'), 'search.html?q=nonexistentxyz');

// ExDoc intercepts bare filenames and drops the fragment on a clean-URL redirect.
window.location.pathname = '/welcome-to-atomvm';
const wakeup = getAutocompleteSuggestions('deep_sleep', window.sidebarNodes)
    .findIndex(s => s.link === 'esp.html#deep_sleep_enable_gpio_wakeup/2');
assert.ok(wakeup >= 0);
assert.equal(submit('deep_sleep', ...Array(wakeup + 1).fill('ArrowDown')), './esp.html#deep_sleep_enable_gpio_wakeup/2');
window.location.pathname = '/welcome-to-atomvm.html';

const items = [
    { ref: 'runtime.html', type: 'module', title: 'read_pin', doc: 'read-pin' },
    { ref: 'gpio.html', type: 'function', title: 'read', doc: 'read pin' }
];
const sidebar = { modules: [{ id: 'runtime', group: 'libAtomVM (C)' }] };
const search = query => runFullTextSearch(query, items, sidebar).results.map(r => r.ref);
assert.deepEqual(search('lang:c nonexistentxyz'), []);
assert.deepEqual(search('lang:c read missing'), ['runtime.html']);
assert.deepEqual(search('type:function read missing'), ['gpio.html']);
assert.deepEqual(search('"read pin"'), ['gpio.html']);
assert.deepEqual(search('readpin'), ['runtime.html', 'gpio.html']);

// Loading the runtime index for a search must not change the application sidebar.
document.currentScript = { hasAttribute: () => false };
require(path.resolve(process.argv[4]));
require(path.resolve(process.argv[5]));
require(path.resolve(process.argv[6]));
const runtime = window.runtimeSidebarNodes;
const runtimePages = new Set(window.sidebarNodes.runtimePages);
assert.ok(runtimePages.has('c-runtime.html'));
assert.ok(runtimePages.has('libatomvm-context.html'));
assert.ok(window.sidebarNodes.modules.every(m => !runtimePages.has(`${m.id}.html`)));
assert.ok(global.searchData.items.every(i => !runtimePages.has(i.ref.split('#')[0])));
assert.ok(window.runtimeSearchData.items.every(i => runtimePages.has(i.ref.split('#')[0])));
const matches = runFullTextSearch('lang:c mailbox', window.runtimeSearchData.items, runtime).results;
assert.ok(matches.some(r => r.ref.startsWith('libatomvm-mailbox.html')));
assert.ok(matches.some(r => r.ref.startsWith('atomvm-internals.html')));
document.getElementById = id => id === 'c-list-tab-button' ? { hasAttribute: () => true } : null;
assert.equal(submit('mailbox'), 'search.html?q=mailbox&filter=c');
