const cache = require('./cache');

function store() {
  cache.set('k', source());
  // ruleid: collection_model_require_binding
  sink(cache.get('k'));
}

function readAtTaintedKey() {
  // ok: collection_model_require_binding
  sink(cache.get(source()));
}

function clean() {
  cache.set('k', 'constant');
  // ok: collection_model_require_binding
  sink(cache.get('k'));
}
