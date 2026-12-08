import * as THREE from 'three';
import {fogTransmissionGLSL} from './fog-optics.generated.js';
import {emptyShadow, plumeShareGLSL, scatterPhaseGLSL} from './fog.js';

// Analytic beams: the fog a spot lights, drawn without marching the room.
// Every lit beam is here, and the pass draws what the march does not: lights
// outside the full-light budget, every light when the fog draws through the
// haze path (the low tier, and any room whose fog is even: see
// `VolumetricFog.path`), and a full light on each view ray clear of the
// plume's box (`VolumetricFog.marchBox()`). On the haze path it also writes
// where along the view each beam's light is, for the composite to keep that
// light off thin objects in front of it (`render({depth})`). One closed frustum is instanced per light as
// a bounding volume and drawn additively into the fog's reduced raster, before
// the depth-aware composite and bloom. Each covered pixel solves its view ray
// against the light's cone and integrates the raymarch's own single-scattering
// model over that interval: the spot profile, the lens disk, the forward
// scatter halo, intensity / distance², phase with its side-on gain, and extinction on the
// incident and view paths. The samples are spaced by equal angle seen from the
// light's apex, which makes the 1 / distance² term constant, so a few suffice
// where the march needs dozens of steps through mostly empty air. Opaque depth
// comes from the scene target the fog already reads; the scene is never
// rendered a second time. Zero fog draws nothing.

const vertexShader = `precision highp float;
in vec3 position;
in vec3 beamPosition, beamDirection;
in vec4 beamColor; // linear rgb × intensity, penumbra
in vec4 beamShape; // aperture radius, tan(half-angle), reach, apex distance
in vec2 beamShadow; // shadow slot (or -1), the light's full-light weight
uniform mat4 viewMatrix, projectionMatrix;
uniform vec3 room;
out vec3 vWorld;
flat out vec3 vApex, vAxis, vColor;
flat out vec4 vCone; // outer cosine, inner cosine, optical tangent, lens distance from the apex
flat out vec4 vHalo; // halo cosine, halo tangent increment, range, shadow slot
flat out float vShade;
void main(){
  float along=clamp(.5-position.y,0.,1.);
  vec3 axis=normalize(beamDirection);
  vec3 helper=abs(axis.y)<.95?vec3(0.,1.,0.):vec3(1.,0.,0.);
  vec3 u=normalize(cross(helper,axis)),v=cross(axis,u);
  float angle=atan(beamShape.y),haloAngle=max(angle,min(1.54,angle+.23));
  float haloTangent=tan(haloAngle)-beamShape.y;
  // The frustum bounds the halo; 1.0064 circumscribes the 28-gon about it.
  float s=along*beamShape.z;
  float radius=(beamShape.x+s*(beamShape.y+haloTangent))*1.0064;
  vec3 world=beamPosition+axis*s+(u*position.x+v*position.z)*radius;
  vWorld=world; vAxis=axis; vApex=beamPosition-axis*beamShape.w; vColor=beamColor.rgb;
  vCone=vec4(cos(angle),cos(angle*(1.-clamp(beamColor.w,0.,1.))),beamShape.y,beamShape.w);
  vHalo=vec4(cos(haloAngle),haloTangent,max(room.x,max(room.y,room.z))*2.5+beamShape.w,beamShadow.x); vShade=beamShadow.y;
  gl_Position=projectionMatrix*viewMatrix*vec4(world,1.);
  // The frustum is a bounding volume, not a surface: a wide flood's far cap
  // can lie beyond the camera's far plane and must still cover its pixels.
  gl_Position.z=0.;
}`;

// CORE is the samples per ray inside the optical cone. Uneven fog (EVEN
// undefined) reads the density grid at every sample; an even room is one
// uniform and no taps.
const fragmentShader = `precision highp float;
precision highp sampler3D;
${fogTransmissionGLSL}
in vec3 vWorld;
flat in vec3 vApex, vAxis, vColor;
flat in vec4 vCone, vHalo;
flat in float vShade;
uniform vec3 cameraPosition, room;
uniform sampler2D sceneDepth;
uniform sampler3D densityTexture;
uniform mat4 viewMatrix;
uniform vec2 resolution;
uniform float nearPlane, farPlane, amount, extinctionPerM, evenDensity;
uniform highp sampler2DShadow shadow0, shadow1, shadow2, shadow3;
uniform mat4 shadowMatrix[4];
uniform float shadowBias[4];
${plumeShareGLSL}
// The march's share of this view ray (plumeShare). A full light's weight
// times it is drawn by the march; the rest of the beam is drawn here.
float share;
out vec4 beamOutput;
${scatterPhaseGLSL}
vec3 viewRay;
float viewDepth(float z){return (nearPlane*farPlane)/(farPlane-(farPlane-nearPlane)*z);}
#ifdef EVEN
float densityAt(vec3 p){return evenDensity;}
#else
float densityAt(vec3 p){
  vec3 coordinate=vec3(p.x/room.x+.5,p.y/room.y,p.z/room.z+.5);
  return amount*texture(densityTexture,clamp(coordinate,vec3(0.),vec3(1.))).r;
}
#endif
float shadowCompare(int slot,vec3 coordinate){
  if(slot==0)return texture(shadow0,coordinate);
  if(slot==1)return texture(shadow1,coordinate);
  if(slot==2)return texture(shadow2,coordinate);
  return texture(shadow3,coordinate);
}
// What this pass draws of the light at a point, of 1. A light of full-light
// weight W is split three ways: 1 - W has no slot and is drawn here
// unshadowed, W × share is the march's, and W × (1 - share) is drawn here
// under the light's shadow map (one comparison tap: the dithered samples
// along the ray soften the edge).
float visibility(int slot,vec3 position){
  float open=1.;
  if(slot>=0){
    vec4 coordinate=shadowMatrix[slot]*vec4(position,1.);coordinate.xyz/=coordinate.w;
    if(!(coordinate.w<=0.||coordinate.z<0.||coordinate.z>1.||any(lessThan(coordinate.xy,vec2(0.)))||any(greaterThan(coordinate.xy,vec2(1.)))))
      open=shadowCompare(slot,vec3(coordinate.xy,coordinate.z+shadowBias[slot]));
  }
  return 1.-vShade*(1.-(1.-share)*open);
}
// The view ray's interval inside a cone of this light, clipped to [lo, hi],
// to the lens plane and to the light's range (the raymarch's coneHit).
vec2 coneHit(float angleCos,vec3 ro,vec3 rd,float lo,float hi){
  vec3 q=ro-vApex;float axial=dot(q,vAxis),slope=dot(rd,vAxis);
  float plane=vCone.w;
  if(abs(slope)<1e-7){if(axial<plane)return vec2(1.,0.);}
  else if(slope>0.)lo=max(lo,(plane-axial)/slope);else hi=min(hi,(plane-axial)/slope);
  float range=vHalo.z;
  {float b=dot(q,rd),discriminant=b*b-dot(q,q)+range*range;
   if(discriminant<0.)return vec2(1.,0.);float root=sqrt(discriminant);lo=max(lo,-b-root);hi=min(hi,-b+root);}
  float cos2=angleCos*angleCos;
  float a=slope*slope-cos2,b=2.*(axial*slope-cos2*dot(q,rd)),c=axial*axial-cos2*dot(q,q);
  if(abs(a)<1e-7){if(abs(b)<1e-7){if(c<0.)return vec2(1.,0.);}else if(b>0.)lo=max(lo,-c/b);else hi=min(hi,-c/b);}
  else{float discriminant=b*b-4.*a*c;
   if(discriminant<0.){if(a<0.)return vec2(1.,0.);}
   else{float root=sqrt(discriminant),first=(-b-root)/(2.*a),last=(-b+root)/(2.*a);
    if(first>last){float swap=first;first=last;last=swap;}
    if(a<0.){lo=max(lo,first);hi=min(hi,last);}else if(slope>0.)lo=max(lo,last);else hi=min(hi,first);}}
  return vec2(lo,hi);
}
// What the light sends toward the eye from one point, per unit of scattered
// light there, without the 1 / distance² term (the sampling owns it).
float incident(vec3 position,float density,bool halo){
  vec3 delta=position-vApex;float distance=length(delta);
  float axial=dot(delta,vAxis),path=max(0.,axial-vCone.w);
  vec3 lateral=delta-axial*vAxis;float radial=length(lateral);
  float spot;vec3 shadowPoint=position;
  if(halo){
    // Forward scatter just outside the optical field; zero width at the lens.
    float coreRadius=axial*vCone.z,width=path*vHalo.y,outside=radial-coreRadius;
    if(width<=0.||outside<=0.||outside>=width)return 0.;
    spot=smoothstep(0.,width*.15,outside)*.26*(1.-fogTransmission(extinctionPerM,density,path))*(1.-smoothstep(0.,width,outside));
    shadowPoint=vApex+axial*vAxis+lateral*min(1.,.98*coreRadius/max(radial,.001));
  }else{
    spot=smoothstep(vCone.x,max(vCone.x+.00001,vCone.y),axial/max(distance,.001));
    if(vCone.w>0.){
      // The lens fills its clear aperture; the angular penumbra develops downstream.
      float radius=vCone.w*vCone.z;
      spot=mix(1.-smoothstep(.88*radius,radius,radial),spot,smoothstep(0.,2.*radius,path));
    }
  }
  float range=vHalo.z;
  if(spot<.00001||distance>=range)return 0.;
  float falloff=pow(clamp(1.-pow(distance/range,4.),0.,1.),2.);
  // The raymarch floors distance² at .25; the sampling weight assumed 1 / distance².
  float floorCorrection=distance*distance/max(.25,distance*distance);
  vec3 optical=vApex+vCone.w*vAxis;
  float transmission=fogTransmission(extinctionPerM,densityAt(mix(optical,shadowPoint,.5)),length(shadowPoint-optical));
  return spot*falloff*floorCorrection*transmission*visibility(int(vHalo.w),shadowPoint)*scatterPhase(dot(delta,viewRay)/max(distance,.001),vCone.x);
}
// ∫ scatter · view transmission · incident / distance² over [lo, hi], by
// midpoints of equal angle about the apex: dt / distance² = dθ / h.
float integrate(vec3 ray,float lo,float hi,float entry,float viewDensity,float jitter,int count,bool halo){
  if(hi<=lo)return 0.;
  vec3 q=cameraPosition-vApex;float closest=-dot(q,ray);
  float h=max(length(q+ray*closest),.0005);
  float first=atan((lo-closest)/h),last=atan((hi-closest)/h),sum=0.;
  for(int n=0;n<count;n++){
    float theta=mix(first,last,(float(n)+jitter)/float(count));
    float t=clamp(closest+h*tan(theta),lo,hi);
    vec3 position=cameraPosition+ray*t;
    float density=densityAt(position);
    sum+=density*fogTransmission(extinctionPerM,viewDensity,t-entry)*incident(position,density,halo);
  }
  return sum*extinctionPerM*(last-first)/(h*float(count));
}
// The halo is dim and wide, and brightest just outside the core. Each part
// runs from its inner end (the core's edge, or without a core the direction
// nearest the axis) to the halo's edge, on three fixed nodes: Gauss-Legendre
// under θ = inner + (outer - inner)·x^1.5, which crowds them toward the inner
// end. Fixed nodes leave none of the grain so few dithered samples would.
float haloPart(vec3 ray,float closest,float h,float inner,float outer,vec2 span,float entry,float viewDensity){
  if(inner==outer)return 0.;
  float sum=0.;
  for(int n=0;n<3;n++){
    float t=clamp(closest+h*tan(mix(inner,outer,n==0?.0378349:n==1?.3535534:.8358037)),span.x,span.y);
    vec3 position=cameraPosition+ray*t;
    float density=densityAt(position);
    sum+=(n==0?.1398795:n==1?.4714045:.3924855)*density*fogTransmission(extinctionPerM,viewDensity,t-entry)*incident(position,density,true);
  }
  return sum*extinctionPerM*abs(outer-inner)/h;
}
void main(){
  if(amount<=0.){discard;}
  vec3 ray=normalize(vWorld-cameraPosition);
  // Clip to the room box and the opaque scene, like the raymarch.
  vec3 safe=vec3(abs(ray.x)<1e-7?1e-7:ray.x,abs(ray.y)<1e-7?1e-7:ray.y,abs(ray.z)<1e-7?1e-7:ray.z);
  vec3 a=(vec3(-room.x*.5,0.,-room.z*.5)-cameraPosition)/safe,b=(vec3(room.x*.5,room.y,room.z*.5)-cameraPosition)/safe;
  vec3 enter=min(a,b),leave=max(a,b);
  vec3 forward=-vec3(viewMatrix[0][2],viewMatrix[1][2],viewMatrix[2][2]);
  float opaque=viewDepth(texture(sceneDepth,gl_FragCoord.xy/resolution).r)/max(1e-4,dot(ray,forward));
  float start=max(0.,max(max(enter.x,enter.y),enter.z)),finish=min(min(min(leave.x,leave.y),leave.z),opaque);
  if(finish<=start)discard;
  viewRay=ray;
  share=plumeShare(cameraPosition,ray,start,finish);
  // A full light inside the plume box is all the march's.
  if(vShade*share>=1.)discard;
  vec2 core=coneHit(vCone.x,cameraPosition,ray,start,finish),halo=coneHit(vHalo.x,cameraPosition,ray,start,finish);
  if(halo.y<=halo.x)discard;
  bool lit=core.y>core.x;
#ifdef EVEN
  float viewDensity=evenDensity;
#else
  // The view path's mean density: three taps from the room entry to the far
  // end of the lit interval.
  vec3 from=cameraPosition+ray*start,to=cameraPosition+ray*halo.y;
  float viewDensity=(densityAt(mix(from,to,1./6.))+densityAt(mix(from,to,.5))+densityAt(mix(from,to,5./6.)))/3.;
#endif
  // Interleaved gradient noise dithers the sample offsets across pixels.
  float jitter=fract(52.9829189*fract(dot(gl_FragCoord.xy,vec2(.06711056,.00583715))));
  float sum=0.;
  if(lit)sum+=integrate(ray,core.x,core.y,start,viewDensity,jitter,CORE,false);
  // The halo lies outside the core: before it and after it along the ray.
  vec3 q=cameraPosition-vApex;float closest=-dot(q,ray);vec3 offset=q+ray*closest;float h=max(length(offset),.0005);
  float first=atan((halo.x-closest)/h),last=atan((halo.y-closest)/h);
  vec2 nearest=vec2(dot(vAxis,ray),dot(vAxis,offset)/h);
  vec2 inner=lit?atan((core-closest)/h):vec2(dot(nearest,nearest)>1e-12?atan(nearest.x,nearest.y):0.);
  inner=clamp(inner,first,last);
  sum+=haloPart(ray,closest,h,inner.x,first,halo,start,viewDensity)+haloPart(ray,closest,h,inner.y,last,halo,start,viewDensity);
  vec3 light=vColor*(.92*sum);
  // Alpha says where along the view this light is: its level times the view
  // depth of the middle of the lit interval. Summed over the beams (the haze
  // path blends it), the composite reads the light's mean depth from it and
  // keeps the light off a thin object that stands in front of it.
  float middle=lit?.5*(core.x+core.y):.5*(halo.x+halo.y);
  beamOutput=vec4(light,dot(light,vec3(1./3.))*middle*dot(ray,forward));
}`;

/** Distance along a ray from inside the room box to its first wall/floor/ceiling. */
export function roomExit(origin, direction, room) {
  const half = [room[0] / 2, room[1], room[2] / 2], lower = [-half[0], 0, -half[2]];
  let exit = Infinity;
  for (let axis = 0; axis < 3; axis++) {
    const d = direction[axis];
    if (Math.abs(d) < 1e-9) continue;
    const bound = d > 0 ? half[axis] : lower[axis];
    const t = (bound - origin[axis]) / d;
    if (t >= 0) exit = Math.min(exit, t);
  }
  return Number.isFinite(exit) ? exit : Math.max(...room) * 2;
}

/** How far along a beam's axis the room extends: the frustum must bound the whole cone inside the room. */
export function roomReach(origin, direction, room) {
  const norm = Math.hypot(direction[0], direction[1], direction[2]) || 1;
  let reach = 0;
  for (let corner = 0; corner < 8; corner++) {
    const x = (corner & 1 ? .5 : -.5) * room[0], y = corner & 2 ? room[1] : 0, z = (corner & 4 ? .5 : -.5) * room[2];
    reach = Math.max(reach, ((x - origin[0]) * direction[0] + (y - origin[1]) * direction[1] + (z - origin[2]) * direction[2]) / norm);
  }
  return Math.max(.1, reach);
}

/** Samples per view ray inside a beam's optical cone; each of the halo's two parts takes three fixed nodes. */
export const BEAM_SAMPLES = Object.freeze({core: 6, halo: 3});

export class FakedBeams {
  constructor(capacity = 128) {
    this.capacity = capacity; this.count = 0; this.shadows = []; this.shadowLimit = 4;
    // A closed 28-gon cylinder; the vertex shader shapes it into each frustum.
    const cone = new THREE.CylinderGeometry(1, 1, 1, 28, 1, false);
    const geometry = new THREE.InstancedBufferGeometry();
    geometry.index = cone.index; geometry.setAttribute('position', cone.getAttribute('position'));
    cone.dispose();
    const attribute = (name, size) => {
      const value = new THREE.InstancedBufferAttribute(new Float32Array(capacity * size), size);
      value.setUsage(THREE.DynamicDrawUsage); geometry.setAttribute(name, value); return value;
    };
    this.attributes = {position: attribute('beamPosition', 3), direction: attribute('beamDirection', 3),
      color: attribute('beamColor', 4), shape: attribute('beamShape', 4), shadow: attribute('beamShadow', 2)};
    geometry.instanceCount = 0;
    this.dummyShadow = emptyShadow();
    this.uniforms = {sceneDepth: {value: null}, densityTexture: {value: null},
      room: {value: new THREE.Vector3(12, 5, 10)}, resolution: {value: new THREE.Vector2(1, 1)},
      nearPlane: {value: .08}, farPlane: {value: 100}, amount: {value: 0}, extinctionPerM: {value: 1.25},
      evenDensity: {value: 0}, plumeMin: {value: new THREE.Vector3(1, 1, 1)}, plumeMax: {value: new THREE.Vector3(-1, -1, -1)}, shadowMatrix: {value: Array.from({length: 4}, () => new THREE.Matrix4())},
      shadowBias: {value: new Float32Array(4)}};
    for (let slot = 0; slot < 4; slot++) this.uniforms[`shadow${slot}`] = {value: this.dummyShadow};
    // Only back faces: each covered pixel gets exactly one fragment of the
    // convex frustum, also with the eye inside it.
    const material = even => new THREE.RawShaderMaterial({vertexShader, fragmentShader, uniforms: this.uniforms,
      defines: {CORE: BEAM_SAMPLES.core, ...(even ? {EVEN: ''} : {})},
      glslVersion: THREE.GLSL3, transparent: true, depthTest: false, depthWrite: false, side: THREE.BackSide,
      blending: THREE.CustomBlending, blendEquation: THREE.AddEquation, blendSrc: THREE.OneFactor, blendDst: THREE.OneFactor,
      blendSrcAlpha: THREE.ZeroFactor, blendDstAlpha: THREE.OneFactor, toneMapped: false});
    this.evenMaterial = material(true); this.material = material(false);
    this.mesh = new THREE.Mesh(geometry, this.material); this.mesh.frustumCulled = false;
    this.scene = new THREE.Scene(); this.scene.add(this.mesh);
  }

  /**
   * beams: [{position, direction, color (linear rgb × intensity), penumbra, radius, tangent, reach, apexDistance, shadow, weight}]
   * `reach` bounds the cone along its axis (`roomReach`). `shadow` is the
   * light's own shadow, when it has one; the first `shadowLimit` are used.
   * `weight` is the light's full-light weight (default 1 with a shadow, else
   * 0): that share is shadowed here, and is the march's inside the plume box.
   */
  update(beams) {
    const n = Math.min(this.capacity, beams.length), a = this.attributes;
    this.shadows = [];
    for (let i = 0; i < n; i++) {
      const beam = beams[i];
      a.position.setXYZ(i, beam.position[0], beam.position[1], beam.position[2]);
      a.direction.setXYZ(i, beam.direction[0], beam.direction[1], beam.direction[2]);
      a.color.setXYZW(i, beam.color[0], beam.color[1], beam.color[2], beam.penumbra ?? .5);
      a.shape.setXYZW(i, beam.radius, beam.tangent, beam.reach, beam.apexDistance);
      const slot = beam.shadow && this.shadows.length < Math.min(4, this.shadowLimit) ? this.shadows.push(beam.shadow) - 1 : -1;
      a.shadow.setXY(i, slot, Math.max(0, Math.min(1, beam.weight ?? (beam.shadow ? 1 : 0))));
    }
    for (const value of Object.values(a)) { value.clearUpdateRanges(); value.addUpdateRange(0, n * value.itemSize); value.needsUpdate = true; }
    this.mesh.geometry.instanceCount = this.count = n;
  }

  /**
   * `evenDensity`: the room's one fog density when it is even, else null (the grid is sampled).
   * `march`: the box the fog marches with lights (`VolumetricFog.marchBox()`); none by default.
   * `depth`: also sum each beam's depth into the target's alpha (see the shader's output). Only
   * where the target holds nothing but beams: the march keeps its transmission there.
   */
  render(renderer, camera, target, sceneTarget, {room, amount, extinctionPerM, densityTexture, evenDensity = null, march = null, depth = false}) {
    if (!this.count || !(amount > 0)) return false;
    const u = this.uniforms;
    u.sceneDepth.value = sceneTarget.depthTexture; u.densityTexture.value = densityTexture;
    u.room.value.fromArray(room); u.resolution.value.set(target.width, target.height);
    u.nearPlane.value = camera.near; u.farPlane.value = camera.far; u.amount.value = amount;
    u.extinctionPerM.value = extinctionPerM; u.evenDensity.value = (evenDensity ?? 0) * amount;
    if (march) { u.plumeMin.value.copy(march.min); u.plumeMax.value.copy(march.max); }
    else { u.plumeMin.value.set(1, 1, 1); u.plumeMax.value.set(-1, -1, -1); }
    for (let slot = 0; slot < 4; slot++) {
      const shadow = this.shadows[slot], depth = shadow?.map?.depthTexture;
      // The same forward-depth comparison textures the raymarch requires.
      const usable = depth && depth.compareFunction === THREE.LessEqualCompare;
      u[`shadow${slot}`].value = usable ? depth : this.dummyShadow;
      if (usable) { u.shadowMatrix.value[slot].copy(shadow.matrix); u.shadowBias.value[slot] = shadow.bias ?? -0.0002; }
      else u.shadowMatrix.value[slot].identity();
    }
    this.mesh.material = evenDensity == null ? this.material : this.evenMaterial;
    this.mesh.material.blendSrcAlpha = depth ? THREE.OneFactor : THREE.ZeroFactor;
    const previous = renderer.getRenderTarget(), autoClear = renderer.autoClear;
    try {
      renderer.autoClear = false; renderer.setRenderTarget(target); renderer.render(this.scene, camera);
    } finally { renderer.setRenderTarget(previous); renderer.autoClear = autoClear; }
    return true;
  }

  /** Builds both programs ahead of their first frame (see `VolumetricFog.warm`). */
  warm(renderer, camera) {
    const material = this.mesh.material;
    for (const each of [this.material, this.evenMaterial]) { this.mesh.material = each; renderer.compile(this.scene, camera); }
    this.mesh.material = material;
  }

  stats() { return {count: this.count, capacity: this.capacity, shadows: this.shadows.length}; }

  dispose() {
    this.mesh.geometry.dispose(); this.material.dispose(); this.evenMaterial.dispose(); this.dummyShadow.dispose();
    this.scene.clear(); this.count = 0; this.shadows = [];
  }
}
