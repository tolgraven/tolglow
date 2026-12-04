export const schema = 1;
export const maxPlanBytes = 4 * 1024 * 1024;
const maxVariants = 128;
const sourceFields = ['baseVertex', 'baseFragment', 'vertexGlsl', 'fragmentGlsl',
  'prefixVertex', 'prefixFragment'];

// Define order matters when a macro refers to an earlier definition.
export function sourceKey(parameters) {
  const {
    customVertexShaderID, customFragmentShaderID, rendererExtensionParallelShaderCompile,
    vertexShader, fragmentShader, uniforms, defines, ...variant
  } = parameters;
  const fields = Object.keys(variant).sort().map(name => [name, variant[name]]);
  const macros = Object.entries(defines || {});
  const portableScalar = value => value == null || ['boolean', 'string'].includes(typeof value) ||
    Number.isFinite(value);
  if (![...fields, ...macros].every(([, value]) => portableScalar(value))) return null;
  return JSON.stringify([fields, macros], (_, value) => value === undefined ? ['undefined'] : value);
}

export function eligiblePlan(plan, build) {
  if (plan?.schema !== schema || plan.build !== build || !Array.isArray(plan.entries) ||
      plan.entries.length > maxVariants) return null;
  const entries = new Map();
  let count = 0;
  for (const item of plan.entries) {
    if (!Array.isArray(item) || item.length !== 2) return null;
    const [key, bucket] = item;
    if (typeof key !== 'string' || !key || entries.has(key) || !Array.isArray(bucket) ||
        !bucket.length || (count += bucket.length) > maxVariants) return null;
    for (const entry of bucket) {
      if (entry === null || typeof entry !== 'object' ||
          !sourceFields.every(field => typeof entry[field] === 'string') ||
          !entry.vertexGlsl || !entry.fragmentGlsl) return null;
    }
    entries.set(key, bucket);
  }
  return entries;
}

// The digest belongs to the trusted experiment runner, separately from the
// response. A hash stored alongside imported GLSL cannot vouch for its source.
export async function readPlan(response, build, trustedDigest) {
  if (!response.ok || !response.body || !/^[a-f0-9]{64}$/.test(trustedDigest)) return null;
  const chunks = [];
  let size = 0;
  const reader = response.body.getReader();
  try {
    while (true) {
      const {value, done} = await reader.read();
      if (done) break;
      size += value.byteLength;
      if (size > maxPlanBytes) {
        await reader.cancel();
        return null;
      }
      chunks.push(value);
    }
  } finally {
    reader.releaseLock();
  }
  const bytes = new Uint8Array(size);
  let offset = 0;
  for (const chunk of chunks) {
    bytes.set(chunk, offset);
    offset += chunk.byteLength;
  }
  const hash = await crypto.subtle.digest('SHA-256', bytes);
  const digest = Array.from(new Uint8Array(hash), byte => byte.toString(16).padStart(2, '0')).join('');
  if (digest !== trustedDigest) return null;
  try {
    return eligiblePlan(JSON.parse(new TextDecoder('utf-8', {fatal: true}).decode(bytes)), build);
  } catch {
    return null;
  }
}

export function findSource(entries, key, parameters) {
  return entries?.get(key)?.find(entry => entry.baseVertex === parameters.vertexShader &&
    entry.baseFragment === parameters.fragmentShader);
}
