// THE PINNED `typescript` the family and concept readers parse with. js_tools.py installs it outside any checkout and names that
// node_modules in JS_QUALITY_NODE_MODULES; a bare require('typescript') would find a consumer's own copy first whenever the
// library sits below the consumer's node_modules (a submodule), and a consumer's version is not the one the measures are held to.
'use strict';

const path = require('node:path');

const modules = process.env.JS_QUALITY_NODE_MODULES;

module.exports = require(modules ? path.join(modules, 'typescript') : 'typescript');
