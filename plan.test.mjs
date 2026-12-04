import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import test from 'node:test';
import * as cache from './plan.mjs';

const {eligiblePlan, findSource, schema, sourceKey} = cache;
const parameters = {
  shaderType: 'ShaderMaterial', precision: 'highp', outputColorSpace: 'srgb',
  defines: {STEPS: 24, MAX_LIGHTS: 'STEPS'}, numSpotLights: 8, numSpotLightShadows: 1,
  extensionClipCullDistance: true, glslVersion: '300 es',
  vertexShader: 'assembled vertex input', fragmentShader: 'assembled fragment input',
  customVertexShaderID: 4, customFragmentShaderID: 17, rendererExtensionParallelShaderCompile: true
};
const source = {baseVertex: parameters.vertexShader, baseFragment: parameters.fragmentShader,
  vertexGlsl: 'cached vertex', fragmentGlsl: 'cached fragment', prefixVertex: '', prefixFragment: ''};
const key = sourceKey(parameters);
const build = 'release-digest';
const plan = {schema, build, entries: [[key, [source]]]};

test('context-local IDs, field ordering and uniform values leave the source identity unchanged', () => {
  assert.equal(sourceKey({
    ...Object.fromEntries(Object.entries(parameters).reverse()),
    customVertexShaderID: 12, customFragmentShaderID: 0,
    rendererExtensionParallelShaderCompile: false, uniforms: {color: {value: 1}}
  }), key);
});

test('compiled shader and effective target inputs change identity', () => {
  for (const changes of [
    {precision: 'mediump'}, {outputColorSpace: 'display-p3'}, {numSpotLights: 3},
    {numSpotLightShadows: 2}, {extensionClipCullDistance: false}, {glslVersion: null},
    {shaderType: 'RawShaderMaterial'}, {defines: {MAX_LIGHTS: 'STEPS', STEPS: 24}},
    {defines: {STEPS: 32, MAX_LIGHTS: 'STEPS'}}
  ]) assert.notEqual(sourceKey({...parameters, ...changes}), key, JSON.stringify(changes));
  assert.equal(sourceKey({...parameters, futureVariant: {complex: true}}), null);
});

test('valid current-build plan round-trips and editing either source stage misses', () => {
  const entries = eligiblePlan(JSON.parse(JSON.stringify(plan)), build);
  assert.deepEqual(findSource(entries, key, parameters), source);
  for (const stage of ['vertexShader', 'fragmentShader'])
    assert.equal(findSource(entries, key, {...parameters, [stage]: 'edited'}), undefined);
});

test('missing and incompatible plans miss without throwing', () => {
  assert.equal(eligiblePlan(undefined, build), null);
  assert.equal(eligiblePlan({...plan, schema: schema + 1}, build), null);
  assert.equal(eligiblePlan({...plan, build: 'older-release'}, build), null);
});

test('invalid, ambiguous or oversized entries miss without throwing', () => {
  for (const entries of [
    [null], [[key]], [[key, {}]], [[key, [null]]], [[key, [{...source, vertexGlsl: 4}]]],
    [[key, [source]], [key, [source]]], [[key, Array(129).fill(source)]]
  ]) assert.equal(eligiblePlan({...plan, entries}, build), null);
});

test('only the separately trusted payload digest admits validated source', async () => {
  const sha = value => createHash('sha256').update(value).digest('hex');
  const trusted = JSON.stringify(plan);
  const edited = JSON.stringify({...plan, entries: [[key, [{...source, fragmentGlsl: 'altered'}]]]});
  assert.deepEqual(findSource(await cache.readPlan(new Response(trusted), build, sha(trusted)),
    key, parameters), source);
  assert.equal(await cache.readPlan(new Response(edited), build, sha(trusted)), null);
  assert.equal(await cache.readPlan(new Response(trusted, {status: 404}), build, sha(trusted)), null);
  assert.equal(await cache.readPlan(new Response('{"bad"'), build, sha('{"bad"')), null);
  assert.equal(await cache.readPlan(new Response(trusted), build, null), null);
  assert.equal(await cache.readPlan(new Response(' '.repeat(cache.maxPlanBytes + 1)), build, sha(trusted)), null);
});
