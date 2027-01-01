// -----------------------------------------------------------------------------
// MODsemLab
// A jamovi module for latent moderation in covariance-based structural
// equation modeling, with evidence-based methodological guidance.
//
// Copyright (C) 2027 Arquímedes De León Chacón Chacón
//
// This file is part of MODsemLab, licensed under the GNU Affero General Public
// License, version 3 or later. See https://www.gnu.org/licenses/.
// -----------------------------------------------------------------------------

// Keeps the structural rows and the quadratic effects in step with the
// construct box. Adapted from PLSsemLab's plssem.events.js, which follows
// SEMLj's interface: rows follow their construct by name, and the supplier's
// "update" and "change" handlers never declare custom variables, because that
// refreshes the supplier and would loop.
// ES: Mantiene las filas estructurales y los efectos cuadráticos al día con la
// caja de constructos. Adaptado del plssem.events.js de PLSsemLab.

const jmvUtils = function() {
    return typeof utils !== 'undefined' ? utils : null;
};

const clone = function(value, ifNull) {
    if (value === undefined || value === null)
        return ifNull;
    return JSON.parse(JSON.stringify(value));
};

const toItems = function(context, values) {
    let u = jmvUtils();
    if (u && typeof u.valuesToItems === 'function')
        return u.valuesToItems(values, FormatDef.variable);
    return context.valuesToItems(values, FormatDef.variable);
};

const events = {

    update: function(ui) {
        sync(ui, this);
    },

    onConstructsChanged: function(ui) {
        sync(ui, this);
    },

    onPredictorsChanged: function(ui) {
        cleanRows(ui, this);
    },

    // The supplier asks for its items: give it the current construct names
    // (jmv's anova.js fills modelSupplier the same way). No custom variables
    // here: declaring them refreshes the supplier and would loop.
    // ES: El supplier pide sus ítems: se le dan los nombres actuales (como el
    // anova.js de jmv). Sin variables personalizadas aquí: declararlas
    // refresca el supplier y entraría en bucle.
    onUpdateConstructSupplier: function(ui) {
        ui.constructSupplier.setValue(toItems(this, constructNames(ui, this)));
    },

    // Quadratic effects are chosen among the paths, "Predictor → Outcome".
    // ES: Los efectos cuadráticos se eligen entre las rutas.
    onUpdatePathSupplier: function(ui) {
        ui.pathSupplier.setValue(toItems(this, pathNames(ui, this)));
    },

    onSupplierChange: function(ui) {
    }
};

// The simple paths of the structural rows, as "Predictor → Outcome"
// (interaction terms left out).
// ES: Las rutas simples de las filas, como "Predictor → Resultado".
const pathNames = function(ui, context, rows, names) {
    names = names || context.workspace.constructNames || constructNames(ui, context);
    rows = rows || clone(ui.structural.value(), []);
    let out = [];
    for (let i = 0; i < names.length; i++)
        for (let raw of (Array.isArray(rows[i]) ? rows[i] : [])) {
            let t = asTerm(raw);
            if (t !== null && t.length === 1)
                out.push(t[0] + ' \u2192 ' + names[i]);
        }
    return out;
};

// Keeps the custom variables (construct names and path names) and the list
// of left-out paths in step with the model.
// ES: Mantiene las variables personalizadas y la lista de rutas excluidas
// al día con el modelo.
const syncPaths = function(ui, context, names, rows) {
    let paths = pathNames(ui, context, rows, names);
    let key = names.concat(paths).join('\u0001');
    if (context.workspace.customKey !== key) {
        context.workspace.customKey = key;
        context.setCustomVariables(names.concat(paths).map(name => (
            { name: name, measureType: 'none', dataType: 'none', levels: [] })));
    }
    if (ui.pathSupplier)
        ui.pathSupplier.setValue(toItems(context, paths));
    if (ui.quadratic) {
        let chosen = clone(ui.quadratic.value(), []);
        let kept = chosen.filter(term => {
            let t = asTerm(term);
            return t !== null && t.length === 1 && paths.indexOf(t[0]) !== -1;
        });
        if (JSON.stringify(kept) !== JSON.stringify(chosen))
            ui.quadratic.setValue(kept);
    }
};

// Default names for unnamed constructs.
// ES: Nombres por defecto para constructos sin nombre.
const defaultNames = function(ui) {
    ui.constructs.applyToItems(0, (item, index) => {
        let value = item.controls[0].value();
        if ( ! value || value.trim() === '')
            item.controls[0].setValue('Construct ' + (index + 1));
    });
};

// Constructs that can enter the structural model: a name and at least one
// indicator, without repeated names. R/model.R applies the same rule.
// ES: Constructos que pueden entrar al modelo: nombre y al menos un
// indicador, sin nombres repetidos. R/model.R aplica la misma regla.
const constructNames = function(ui, context) {
    let names = [];
    for (let block of clone(ui.constructs.value(), [])) {
        if ( ! block || typeof block.label !== 'string')
            continue;
        let label = block.label.trim();
        if (label === '' || ! Array.isArray(block.vars) || block.vars.length === 0)
            continue;
        if (names.indexOf(label) === -1)
            names.push(label);
    }
    return names;
};

// A term is a list of construct names (one name, or two for an interaction).
// ES: Un término es una lista de nombres (uno, o dos para una interacción).
const asTerm = function(term) {
    if (Array.isArray(term))
        return term;
    if (typeof term === 'string')
        return [term];
    return null;
};

const cleanTerms = function(terms, self, names) {
    let out = [];
    let seen = {};
    for (let raw of (Array.isArray(terms) ? terms : [])) {
        let term = asTerm(raw);
        if (term === null || term.length === 0)
            continue;
        if (term.indexOf(self) !== -1)
            continue;
        if ( ! term.every(name => names.indexOf(name) !== -1))
            continue;
        let key = term.slice().sort().join(':');
        if (seen[key])
            continue;
        seen[key] = true;
        out.push(term);
    }
    return out;
};

// Row headers: the construct name on each row followed by an arrow (the
// row lists what predicts it), as SEMLj's labelize.
// ES: Encabezados de fila: el nombre del constructo y una flecha (la fila
// lista lo que lo predice), como el labelize de SEMLj.
const labelize = function(ui, names) {
    ui.structural.applyToItems(0, (item, index) => {
        if (index < names.length)
            item.controls[0].setPropertyValue('label', names[index] + ' \u2190');
    });
};

// A renamed construct keeps its quadratic effects.
// ES: Un constructo renombrado conserva sus efectos cuadráticos.
const renameQuadratic = function(ui, from, to) {
    let out = clone(ui.quadratic.value(), []).map(term => {
        let t = asTerm(term);
        if (t === null) return term;
        let ends = t[0].split(' \u2192 ').map(x => x === from ? to : x);
        return [ends.join(' \u2192 ')];
    });
    if (out.length > 0)
        ui.quadratic.setValue(out);
};

const sync = function(ui, context) {

    defaultNames(ui);
    let names = constructNames(ui, context);

    ui.constructSupplier.setValue(toItems(context, names));

    // The stored rows belong to the names of the previous call (or, when the
    // analysis is opened, to the current names, in the same order).
    // ES: Las filas guardadas pertenecen a los nombres de la llamada anterior
    // (o, al abrir el análisis, a los nombres actuales, en el mismo orden).
    let rows = clone(ui.structural.value(), []);
    let previous = context.workspace.constructNames || names;
    let byName = {};
    for (let i = 0; i < previous.length; i++)
        byName[previous[i]] = Array.isArray(rows[i]) ? rows[i] : [];

    // A rename: same number of constructs, one position whose name changed.
    // ES: Un renombrado: mismo número de constructos, una posición cambiada.
    if (previous.length === names.length) {
        for (let i = 0; i < names.length; i++) {
            let from = previous[i];
            let to = names[i];
            if (from === to || byName[to] !== undefined || byName[from] === undefined)
                continue;
            byName[to] = byName[from];
            delete byName[from];
            for (let name in byName)
                byName[name] = byName[name].map(term => {
                    let t = asTerm(term);
                    return t === null ? term : t.map(x => x === from ? to : x);
                });
            renameQuadratic(ui, from, to);
        }
    }

    let newRows = names.map(name => cleanTerms(byName[name], name, names));
    // Custom variables only when the names or the paths change (SEMLj
    // declares them on every change; once per change is enough and avoids
    // refreshing the panel on every edit).
    // ES: Variables personalizadas solo cuando cambian los nombres o las
    // rutas.
    syncPaths(ui, context, names, newRows);
    if (JSON.stringify(newRows) !== JSON.stringify(rows))
        ui.structural.setValue(newRows);
    labelize(ui, names);

    context.workspace.constructNames = names;
};

// After a drag into the structural rows: remove a construct from its own row,
// unknown names and repeated terms (SEMLj's cleanSelfEndogenous).
// ES: Tras arrastrar a las filas: quitar al constructo de su propia fila, los
// nombres desconocidos y los términos repetidos.
const cleanRows = function(ui, context) {
    let names = context.workspace.constructNames || constructNames(ui, context);
    let rows = clone(ui.structural.value(), []);
    let newRows = names.map((name, i) => cleanTerms(rows[i], name, names));
    syncPaths(ui, context, names, newRows);
    if (JSON.stringify(newRows) !== JSON.stringify(rows))
        ui.structural.setValue(newRows);
    // Setting the value rebuilds the rows, which drops their headers.
    // ES: Fijar el valor reconstruye las filas y borra sus encabezados.
    labelize(ui, names);
};

module.exports = events;
