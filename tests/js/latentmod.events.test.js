// -----------------------------------------------------------------------------
// MODsemLab: tests of jamovi/js/latentmod.events.js with a stand-in for the
// jamovi panel API (the calls the file uses: value, setValue, applyToItems,
// setPropertyValue, setCustomVariables, valuesToItems, cloneArray). As in
// jamovi, declaring custom variables fires the supplier's "update" event,
// so a handler that does work there would loop: the test fails if it does.
// ES: Pruebas del JS del panel con un sustituto de la API de jamovi. Como en
// jamovi, declarar variables personalizadas dispara el evento "update" del
// supplier; si un manejador hiciera trabajo ahí entraría en bucle y la
// prueba falla.
// Run: node tests/js/latentmod.events.test.js
// -----------------------------------------------------------------------------
const assert = require('assert');
global.FormatDef = { variable: 'variable' };
// As in jamovi 2.7 for jus 3.0 modules: helpers in the global `utils`, none
// on the event context (cloneArray / valuesToItems on `this` do not exist).
// ES: Como en jamovi 2.7 para módulos jus 3.0: utilidades en el global.
global.utils = { valuesToItems: (vals) => vals.map(v => ({ value: v })) };
const ev = require('../../jamovi/js/latentmod.events.js');

let depth = 0, maxDepth = 0, headers = {};
const box = (initial) => {
    let v = JSON.parse(JSON.stringify(initial));
    return {
        value: () => v,
        setValue: (x) => { v = JSON.parse(JSON.stringify(x)); },
        applyToItems: (start, cb) => v.forEach((it, i) => cb({ controls: [{
            value: () => it.label, setValue: (s) => { it.label = s; },
            setPropertyValue: (k, s) => { headers[i] = s; } }] }, i))
    };
};
const ui = {
    constructs: box([{ label: 'COMP', vars: ['c1', 'c2'] }, { label: '', vars: ['l1'] }]),
    quadratic: box([]),
    structural: box([]),
    constructSupplier: { items: [], setValue(x) { this.items = x; } }
};
const ctx = {
    workspace: {},
    setCustomVariables: function() {
        depth++; maxDepth = Math.max(maxDepth, depth);
        if (depth > 5) throw new Error('supplier update loop');
        ev.onUpdateConstructSupplier.call(ctx, ui);
        depth--;
    }
};
const supplier = () => ui.constructSupplier.items.map(i => i.value);
const rows = () => ui.structural.value();

ev.update.call(ctx, ui);
assert.deepStrictEqual(supplier(), ['COMP', 'Construct 2'], 'default name and supplier');
assert.deepStrictEqual(rows(), [[], []], 'one row per construct');

ui.structural.setValue([[], [['COMP'], ['Construct 2'], ['COMP']]]);
ev.onPredictorsChanged.call(ctx, ui);
assert.deepStrictEqual(rows(), [[], [['COMP']]], 'self and duplicate predictors removed');

ui.constructs.value().push({ label: '', vars: ['x1'] });
ev.onConstructsChanged.call(ctx, ui);
assert.deepStrictEqual(supplier(), ['COMP', 'Construct 2', 'Construct 3']);
assert.deepStrictEqual(rows(), [[], [['COMP']], []]);

ui.structural.setValue([[], [['COMP']], [['Construct 2'], ['COMP']]]);
ev.onPredictorsChanged.call(ctx, ui);
ui.constructs.value()[0].label = 'Competence';
ev.onConstructsChanged.call(ctx, ui);
assert.deepStrictEqual(rows(), [[], [['Competence']], [['Construct 2'], ['Competence']]], 'rename follows');
assert.strictEqual(headers[0], 'Competence \u2190', 'row header');

// Removing a predictor rebuilds the rows: the headers must come back.
// ES: Quitar un predictor reconstruye las filas: los encabezados vuelven.
for (let i = 0; i < headers.length; i++) headers[i] = undefined;
ui.structural.setValue([[], [], [['Construct 2'], ['Competence']]]);
ev.onPredictorsChanged.call(ctx, ui);
assert.strictEqual(headers[1], 'Construct 2 \u2190', 'headers after a removal');

ui.constructs.value().splice(1, 1);
ev.onConstructsChanged.call(ctx, ui);
assert.deepStrictEqual(rows(), [[], [['Competence']]], 'removed construct takes its row and predictors');

// Interactions survive a rename, and quadratic effects follow their path.
// ES: Las interacciones sobreviven a un renombrado y los efectos cuadráticos
// siguen a su ruta.
ui.constructs.value().push({ label: 'Out', vars: ['o1'] });
ev.onConstructsChanged.call(ctx, ui);
const two = ui.constructs.value().map(c => c.label);
ui.structural.setValue([[], [], [[two[0]], [two[1]], [two[0], two[1]], [two[1], two[0]]]]);
ev.onPredictorsChanged.call(ctx, ui);
assert.deepStrictEqual(rows()[2], [[two[0]], [two[1]], [two[0], two[1]]], 'the same interaction once');
ui.quadratic.setValue([[two[0] + ' \u2192 Out']]);
ui.constructs.value()[0].label = 'Skill';
ev.onConstructsChanged.call(ctx, ui);
assert.deepStrictEqual(rows()[2], [['Skill'], [two[1]], ['Skill', two[1]]], 'rename inside an interaction');
assert.deepStrictEqual(ui.quadratic.value(), [['Skill \u2192 Out']], 'rename inside a quadratic effect');
ui.structural.setValue([[], [], [[two[1]]]]);
ev.onPredictorsChanged.call(ctx, ui);
assert.deepStrictEqual(ui.quadratic.value(), [], 'a removed path takes its quadratic effect');
console.log('latentmod.events.js: all checks passed');
