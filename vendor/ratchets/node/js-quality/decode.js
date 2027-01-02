// What the node scripts read from a file or another tool is used only once its shape was looked at: a value of another shape is
// refused by name, never read as empty.
'use strict';

function expected(holds, value, what, kind) {
  if (!holds) throw new Error(`${what}: not ${kind}`);
  return value;
}

const object = (value, what) => expected(typeof value === 'object' && value !== null && !Array.isArray(value), value, what, 'an object');
const list = (value, what) => expected(Array.isArray(value), value, what, 'a list');
const text = (value, what) => expected(typeof value === 'string', value, what, 'a string');
const number = (value, what) => expected(typeof value === 'number', value, what, 'a number');

module.exports = { object, list, text, number };
