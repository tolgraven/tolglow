import * as THREE from 'three';
import {fogTransmissionGLSL} from './fog-optics.generated.js';
import {DEFAULT_EXTINCTION_PER_M, ShowAtmosphere} from './show-atmosphere.js';
import { FogField, FOG_PUMP, FOG_QUALITY, fogRasterScale } from './fog-field.js';

// The march is needed only where fog is dense enough to have structure
// (#1531). The fog owns a box around the cells that stand this far above the
// room's even level; a view ray through it is marched with its lights, and
// every other ray takes a short march without lights, its beams drawn
// analytically by the owner's overlay (`beams.js`). Fog below this level is
// smooth, and the analytic beams sample it.
export const PLUME_DENSITY = .05, PLUME_FEATHER_M = .5;
// The share of a view ray's beam light that the march draws: 1 through the
// plume box, 0 clear of it, cross-faded over the box grown by the feather.
// `plumeMin.x` below -1e8 means the whole room; min above max means no box.
const feather = PLUME_FEATHER_M.toFixed(4);
export const plumeShareGLSL = `uniform vec3 plumeMin, plumeMax;
float plumeShare(vec3 origin,vec3 direction,float start,float finish){
 if(plumeMin.x<-1e8)return 1.;
 if(any(greaterThan(plumeMin,plumeMax)))return 0.;
 vec3 safe=vec3(abs(direction.x)<1e-7?1e-7:direction.x,abs(direction.y)<1e-7?1e-7:direction.y,abs(direction.z)<1e-7?1e-7:direction.z);
 vec3 a=(plumeMin-${feather}-origin)/safe,b=(plumeMax+${feather}-origin)/safe,lo=min(a,b),hi=max(a,b);
 return smoothstep(0.,${feather},min(min(min(hi.x,hi.y),hi.z),finish)-max(max(max(lo.x,lo.y),lo.z),start));
}`;

// Side-on gain: the share of the light scattered at a point that goes toward
// the eye, by the cosine between the light's travel and the view ray. The sight
// line along a beam crosses 1 / sin(angle) more lit fog than one across it, and
// with one share for every angle a beam aimed past the camera outshines a
// side-on one by more than a display can show: the side-on beam vanished
// (#1531). This rises from 1 along the beam to 1 + SCATTER_SIDE across it, which
// evens the two out from about ten degrees off the axis. A beam seen end-on is
// as it was. It is a display choice, not a phase function a real haze has.
// It is for beams: a wash is wide across already, and the full gain on washes
// near the camera whites the picture out. Cones up to SCATTER_NARROW_DEG of
// half-angle get all of it, wider ones less by the square of the tangents'
// ratio (a 46 degree wash a quarter: 2.5 across in all).
export const SCATTER_SIDE = 6, SCATTER_NARROW_DEG = 12;
const NARROW_TAN2 = Math.tan(SCATTER_NARROW_DEG * Math.PI / 180) ** 2;
/** scatterPhase(cosine of light travel to view ray, cosine of the cone's half-angle). */
export const scatterPhaseGLSL = `float scatterPhase(float cosine,float coneCos){
 float c2=coneCos*coneCos,side=${SCATTER_SIDE.toFixed(3)}*min(1.,${NARROW_TAN2.toFixed(6)}*c2/max(1e-6,1.-c2));
 return (1.+side*(1.-cosine*cosine))/12.5663706;
}`;
/** The same share on the CPU, for tests and estimates. */
export function scatterPhase(cosine, halfAngle = 0) {
  const side = SCATTER_SIDE * Math.min(1, NARROW_TAN2 / Math.max(1e-6, Math.tan(halfAngle) ** 2));
  return (1 + side * (1 - cosine * cosine)) / (4 * Math.PI);
}

const vertex = `out vec2 vUv;
void main(){vUv=uv;gl_Position=vec4(position.xy,0.0,1.0);}`;

const fogIntegrator = `precision highp float;
precision highp sampler3D;
#include <packing>
${fogTransmissionGLSL}
in vec2 vUv;
uniform sampler2D sceneDepth;
uniform sampler3D densityTexture;
uniform mat4 inverseProjection, cameraWorld;
uniform vec3 eye, room;
uniform vec3 detailMin, detailMax;
uniform float amount, time, mixedDensity, extinctionPerM;
uniform int raySteps, lightCount;
uniform vec3 lightPosition[16], lightDirection[16], lightColor[16];
uniform vec3 lightShape[16]; // half-angle cosine, intensity, maximum distance
uniform vec4 lightProfile[16]; // inner cosine, optical tangent, halo tangent increment, halo cosine
uniform float lightStart[16]; // virtual apex to optical lens plane
uniform vec3 ambientSky,ambientGround;
uniform int lightShadow[16];
uniform highp sampler2DShadow shadow0, shadow1, shadow2, shadow3;
uniform mat4 shadowMatrix[4];
uniform vec2 shadowTexel[4];
uniform float shadowBias[4];
${plumeShareGLSL}

float hash(vec3 p){p=fract(p*0.3183099+vec3(.11,.23,.37));p*=17.;return fract(p.x*p.y*p.z*(p.x+p.y+p.z));}
float noise(vec3 p){vec3 i=floor(p),f=fract(p);f=f*f*(3.-2.*f);
return mix(mix(mix(hash(i),hash(i+vec3(1,0,0)),f.x),mix(hash(i+vec3(0,1,0)),hash(i+vec3(1,1,0)),f.x),f.y),
 mix(mix(hash(i+vec3(0,0,1)),hash(i+vec3(1,0,1)),f.x),mix(hash(i+vec3(0,1,1)),hash(i+vec3(1,1,1)),f.x),f.y),f.z);}
vec2 boxHit(vec3 ro,vec3 rd,vec3 lower,vec3 upper){
 vec3 safe=vec3(abs(rd.x)<1e-7?(rd.x<0.?-1e-7:1e-7):rd.x,abs(rd.y)<1e-7?(rd.y<0.?-1e-7:1e-7):rd.y,abs(rd.z)<1e-7?(rd.z<0.?-1e-7:1e-7):rd.z);
 vec3 a=(lower-ro)/safe,b=(upper-ro)/safe,lo=min(a,b),hi=max(a,b);
 return vec2(max(max(lo.x,lo.y),lo.z),min(min(hi.x,hi.y),hi.z));
}
vec2 roomHit(vec3 ro,vec3 rd){
 return boxHit(ro,rd,vec3(-room.x*.5,0.,-room.z*.5),vec3(room.x*.5,room.y,room.z*.5));
}
float shadowCompare(int slot,vec2 uv,float depth){
 if(slot==0)return texture(shadow0,vec3(uv,depth));
 if(slot==1)return texture(shadow1,vec3(uv,depth));
 if(slot==2)return texture(shadow2,vec3(uv,depth));
 return texture(shadow3,vec3(uv,depth));
}
float visibility(int slot,vec3 position){
 if(slot<0)return 1.;
 vec4 coordinate=shadowMatrix[slot]*vec4(position,1.);coordinate.xyz/=coordinate.w;
 if(coordinate.w<=0.||coordinate.z<0.||coordinate.z>1.||any(lessThan(coordinate.xy,vec2(0.)))||any(greaterThan(coordinate.xy,vec2(1.))))return 1.;
 float depth=coordinate.z+shadowBias[slot];vec2 texel=shadowTexel[slot]*.65;
 return .25*(shadowCompare(slot,coordinate.xy+vec2(-texel.x,-texel.y),depth)+
 shadowCompare(slot,coordinate.xy+vec2(texel.x,-texel.y),depth)+
 shadowCompare(slot,coordinate.xy+vec2(-texel.x,texel.y),depth)+
 shadowCompare(slot,coordinate.xy+texel,depth));
}
${scatterPhaseGLSL}
// The view ray of the pixel being integrated, for the phase.
vec3 viewRay;
vec2 coneHit(int i,float angleCos,vec3 ro,vec3 rd,float lo,float hi){
 vec3 q=ro-lightPosition[i];float axial=dot(q,lightDirection[i]),slope=dot(rd,lightDirection[i]);
 float plane=lightStart[i];
 if(abs(slope)<1e-7){if(axial<plane)return vec2(1.,0.);}
 else if(slope>0.)lo=max(lo,(plane-axial)/slope);else hi=min(hi,(plane-axial)/slope);
 float range=lightShape[i].z;
 if(range>0.){float b=dot(q,rd),discriminant=b*b-dot(q,q)+range*range;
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
vec3 incident(int i,vec3 position,float density,bool halo){
  vec3 delta=position-lightPosition[i];float distance=length(delta);vec3 travel=delta/max(distance,.001);
  float cosine=dot(travel,lightDirection[i]);float outer=lightShape[i].x;
  float inner=lightProfile[i].x;
  float spot=smoothstep(outer,max(outer+.00001,inner),cosine);
  vec3 shadowPoint=position;
  float axial=dot(delta,lightDirection[i]);
  float path=max(0.,axial-lightStart[i]);
  if(!halo && lightStart[i]>0.){
   // The lens fills its clear aperture. Develop the angular penumbra
   // downstream instead of shaping the illuminated disk at the glass.
   float radius=lightStart[i]*lightProfile[i].y;
   float radial=length(delta-axial*lightDirection[i]);
   float disk=1.-smoothstep(.88*radius,radius,radial);
   spot=mix(disk,spot,smoothstep(0.,2.*radius,path));
  }
  if(halo){
   // Forward scattering can illuminate the room just outside the optical
   // field. The additional width starts at zero at the actual lens.
   vec3 lateral=delta-axial*lightDirection[i];
   float coreRadius=axial*lightProfile[i].y;
   float width=path*lightProfile[i].z;
   float radial=length(lateral), outside=radial-coreRadius;
   // The optical core already contributes here. Start the halo continuously
   // outside the core so it cannot count the same light twice at intersections.
   if(width<=0.||outside<=0.||outside>=width)return vec3(0.);
   spot=smoothstep(0.,width*.15,outside)*.26*(1.-fogTransmission(extinctionPerM,density,path))*(1.-smoothstep(0.,width,outside));
   // Sample the shadow on the illuminated edge that feeds this halo.
   shadowPoint=lightPosition[i]+axial*lightDirection[i]+lateral*min(1.,.98*coreRadius/max(radial,.001));
  }
  float range=lightShape[i].z;
  if(spot<.00001||(range>0.&&distance>=range))return vec3(0.);
  float falloff=range>0.?pow(clamp(1.-pow(distance/range,4.),0.,1.),2.):1.;
  float attenuation=falloff/max(.25,distance*distance);
  // Coarse incident-path extinction as well as the independently integrated
  // viewer-path extinction. Density is measured in the same grid for both.
  vec3 optical=lightPosition[i]+lightStart[i]*lightDirection[i];
  vec3 midpoint=mix(optical,shadowPoint,.5);
  vec3 uvw=vec3(midpoint.x/room.x+.5,midpoint.y/room.y,midpoint.z/room.z+.5);
  float incidentDensity=amount*texture(densityTexture,clamp(uvw,vec3(0.),vec3(1.))).r;
  float transmission=fogTransmission(extinctionPerM,incidentDensity,length(shadowPoint-optical));
  return lightColor[i]*lightShape[i].y*spot*attenuation*transmission*scatterPhase(dot(travel,viewRay),lightShape[i].x)*visibility(lightShadow[i],shadowPoint);
}
float densityAt(vec3 position){
 vec3 coordinate=vec3(position.x/room.x+.5,position.y/room.y,position.z/room.z+.5);
 float density=texture(densityTexture,clamp(coordinate,vec3(0.),vec3(1.))).r;
 // Resolved density owns the plume. Coherent advected detail erodes dense jet
 // material into billows; it cannot create fog where the field is empty.
 float localDensity=max(0.,density-mixedDensity);
 float detailWeight=smoothstep(.10,.7,localDensity),structure=1.;
 if(detailWeight>.001){
  vec3 drift=vec3(-time*.13,-time*.04,time*.02);
  vec3 p=position*1.6+drift;
  float warp=noise(p*.55+vec3(3.1,7.9,1.2));p+=vec3(warp,-warp,warp*.6)*1.4;
  float billow=.57*noise(p)+.29*noise(p*2.03+vec3(7.1,1.9,3.7))+.14*noise(p*4.07);
  float folds=smoothstep(.36,.64,billow);
  structure=mix(1.,.08+2.6*folds*folds,detailWeight);
 }
 return (density+(structure-1.)*localDensity)*amount;
}
// whole: light the entire ray whatever the plume box says. The composite
// asks for it at a pixel that no reduced-raster sample stands for.
void integrateFog(out vec4 volumeOutput,bool whole){
 if(amount<=0.){volumeOutput=vec4(0.,0.,0.,1.);return;}
 vec4 farView=inverseProjection*vec4(vUv*2.-1.,1.,1.);farView/=farView.w;
 vec3 farWorld=(cameraWorld*farView).xyz;vec3 ray=normalize(farWorld-eye);
 float depth=texture(sceneDepth,vUv).r;
 vec4 surfaceView=inverseProjection*vec4(vUv*2.-1.,depth*2.-1.,1.);surfaceView/=surfaceView.w;
 vec3 surfaceWorld=(cameraWorld*surfaceView).xyz;
 vec2 interval=roomHit(eye,ray);float start=max(0.,interval.x),finish=min(interval.y,length(surfaceWorld-eye));
 if(finish<=start){volumeOutput=vec4(0.,0.,0.,1.);return;}
 // Clear of the plume box the beams are the overlay's: no light is marched,
 // and a dozen steps carry the smooth fog's extinction and ambient light.
 viewRay=ray;
 float share=whole?1.:plumeShare(eye,ray,start,finish);
 int steps=share>0.?raySteps:min(raySteps,12);
 vec4 lightIntervals[16];int rayLights[16];int rayLightCount=0;
 for(int i=0;i<16;i++){
  if(i>=lightCount||share<=0.)break;
  if(dot(lightColor[i],lightColor[i])<=.000001 || lightShape[i].y<=0.)continue;
  vec4 spans=vec4(coneHit(i,lightShape[i].x,eye,ray,start,finish),
                  coneHit(i,lightProfile[i].w,eye,ray,start,finish));
  // Most screen rays cross very few beams. Cull once, before marching, while
  // retaining each exact clipped interval (including sub-step narrow shafts).
  if(spans.y<=spans.x && spans.w<=spans.z)continue;
  lightIntervals[rayLightCount]=spans;rayLights[rayLightCount]=i;rayLightCount++;
 }
 float baseStep=(finish-start)/float(steps);
 vec2 detailSpan=vec2(1.,0.);
 if(all(lessThan(detailMin,detailMax)))detailSpan=boxHit(eye,ray,detailMin,detailMax);
 // Desktop has fewer spare evaluations than dense base intervals can occupy.
 // Distribute those subdivisions along the whole plume instead of refining
 // only its near end. Integer differences keep the total at most 72.
 bool hasDetail=detailSpan.y>detailSpan.x;
 int detailFirst=hasDetail?int(clamp(floor((detailSpan.x-start)/baseStep),0.,float(steps))):0;
 int detailLast=hasDetail?int(clamp(ceil((detailSpan.y-start)/baseStep),0.,float(steps))):0;
 int detailCount=max(0,detailLast-detailFirst);
 int regularExtra=max(0,72/steps-1);
 int extraLimit=max(0,72-steps);
 int distribute=steps>36?min(extraLimit,detailCount):regularExtra*detailCount;
 // Keep density offsets local to each interval, with the optics sampled at
 // its midpoint. This avoids locking the lit plume texture to march planes.
 float jitter=mix(.25,.75,hash(vec3(gl_FragCoord.xy,13.)));
 vec3 radiance=vec3(0.),lit=vec3(0.);float transmission=1.;
 int baseIndex=0,subdivision=0,subdivisions=1;
 float stepSize=baseStep;
 for(int n=0;n<72;n++){
  if(baseIndex>=steps||transmission<.002)break;
  float baseBegin=start+float(baseIndex)*baseStep;
  if(subdivision==0){
   int local=baseIndex-detailFirst;
   subdivisions=1;
   if(local>=0 && local<detailCount && distribute>0){
    subdivisions+=regularExtra>0?regularExtra:(local+1)*distribute/detailCount-local*distribute/detailCount;
   }
   stepSize=baseStep/float(subdivisions);
  }
  float begin=baseBegin+float(subdivision)*stepSize;
  float distance=begin+(.2+.6*jitter)*stepSize;vec3 position=eye+ray*distance;
  float density=densityAt(position);
  float segment=fogTransmission(extinctionPerM,density,stepSize);
  // A bounded hemisphere approximation makes illuminated plumes visible outside
  // direct spots. Caller owns worklight/bounce estimates; this is not GI.
  // Sky irradiance also reaches material near the floor. A height-only mix
  // incorrectly made a warm white plume look like black smoke at its source.
  vec3 ambient=mix(ambientGround,ambientSky,.65+.15*clamp(position.y/room.y,0.,1.));
  if((density-mixedDensity*amount)*extinctionPerM>.12){
   // Three coarse canopy samples approximate environment occlusion inside a
   // dense plume. Multiple scattering retains a bright floor, unlike opaque
   // smoke. This is a local lighting estimate, not a second fluid simulation.
   // Only fog above the even room counts: an even haze, however dense, has no
   // canopy and must not pay these taps on every step of every ray.
   vec3 coordinate=vec3(position.x/room.x+.5,position.y/room.y,position.z/room.z+.5);
   float canopy=0.;
   canopy+=texture(densityTexture,clamp(coordinate+vec3(.15,.3,.05)/room,vec3(0.),vec3(1.))).r*.3;
   canopy+=texture(densityTexture,clamp(coordinate+vec3(.32,.7,.12)/room,vec3(0.),vec3(1.))).r*.4;
   canopy+=texture(densityTexture,clamp(coordinate+vec3(.55,1.3,.2)/room,vec3(0.),vec3(1.))).r*.6;
   ambient*=.78+.22*fogTransmission(extinctionPerM,canopy*amount,.56);
  }
  radiance+=transmission*(1.-segment)*.92*ambient;
  for(int light=0;light<16;light++){
   if(light>=rayLightCount)break;
   int i=rayLights[light];
   for(int layer=0;layer<2;layer++){
    bool halo=layer==1;
    vec2 span=halo?lightIntervals[light].zw:lightIntervals[light].xy;
    float lo=max(begin,span.x),hi=min(begin+stepSize,span.y);
    if(hi<=lo)continue;
    vec3 samplePosition=eye+ray*((lo+hi)*.5);
    // A span covering the whole interval samples exactly the step's own point,
    // so reuse its density instead of evaluating the detail noise again.
    float localDensity=lo<=begin&&hi>=begin+stepSize?density:densityAt(eye+ray*(lo+(.2+.6*jitter)*(hi-lo)));
    if(localDensity<=0.)continue;
    float foreground=fogTransmission(extinctionPerM,density,lo-begin);
    lit+=transmission*foreground*(1.-fogTransmission(extinctionPerM,localDensity,hi-lo))*.92*
       incident(i,samplePosition,localDensity,halo);
   }
  }
  transmission*=segment;
  subdivision++;
  if(subdivision>=subdivisions){baseIndex++;subdivision=0;}
 }
 volumeOutput=vec4(radiance+share*lit,transmission);
}`;

export const FOG_FRAGMENT = `${fogIntegrator}
out vec4 volumeOutput;
void main(){integrateFog(volumeOutput,false);}`;

export const FOG_COMPOSITE_FRAGMENT = `${fogIntegrator}
out vec4 compositeOutput;
uniform sampler2D sceneColor,volume;
uniform vec2 volumeSize;
uniform float nearPlane,farPlane;
float viewDepth(float z){return (nearPlane*farPlane)/(farPlane-(farPlane-nearPlane)*z);}
void main(){
 vec4 color=texture(sceneColor,vUv);
 if(amount<=0.){compositeOutput=color;return;}
 float center=viewDepth(texture(sceneDepth,vUv).r);
 vec2 p=vUv*volumeSize-.5,base=floor(p),fraction=fract(p);
 vec4 fog=vec4(0.);float total=0.;
 for(int y=0;y<2;y++)for(int x=0;x<2;x++){
  vec2 uv=(base+vec2(float(x),float(y))+.5)/volumeSize;
  float neighbor=viewDepth(texture(sceneDepth,uv).r);
  float spatial=(x==0?1.-fraction.x:fraction.x)*(y==0?1.-fraction.y:fraction.y);
  float weight=spatial*exp(-abs(neighbor-center)/max(.03,center*.012));
  fog+=texture(volume,uv)*weight;total+=weight;
 }
 // All neighboring samples can lie behind a thin foreground surface. Integrate
 // this pixel up to its actual depth instead of discarding the medium in front,
 // with its lights: the overlay's beams are only in the samples.
 if(total>.00001)fog/=total;else integrateFog(fog,true);
 compositeOutput=vec4(color.rgb*fog.a+fog.rgb,color.a);
}`;

// Low-cost atmosphere for tiers without a raymarch (#782): eight jittered taps
// of the same density field give camera-path extinction and ambient
// in-scattering at full resolution in the composite itself. There is no
// per-light loop or shadow lookup; beams come from the faked cones drawn after
// this pass. Zero amount copies the scene exactly, as the raymarch does.
export const HAZE_COMPOSITE_FRAGMENT = `precision highp float;
precision highp sampler3D;
${fogTransmissionGLSL}
in vec2 vUv;
out vec4 compositeOutput;
uniform sampler2D sceneColor, sceneDepth;
uniform sampler3D densityTexture;
uniform mat4 inverseProjection, cameraWorld;
uniform vec3 eye, room, ambientSky, ambientGround;
uniform float amount, extinctionPerM, time, nearPlane, farPlane;
uniform sampler2D volume;
uniform vec2 volumeSize;
uniform bool beamLayer;
float viewDepth(float z){return (nearPlane*farPlane)/(farPlane-(farPlane-nearPlane)*z);}
// Faked beams are drawn into the reduced raster; upsample them with the same
// opaque-depth weights as the raymarch composite.
// A thin foreground object can have no sample at its depth: every neighbour
// sees past it. Each sample's alpha holds its light's mean view depth (times
// its level, see beams.js), so such a pixel takes the neighbours' light that
// lies in front of it and leaves what lies behind.
vec3 beams(float depth){
 if(!beamLayer)return vec3(0.);
 float center=viewDepth(depth);
 vec2 p=vUv*volumeSize-.5,base=floor(p),fraction=fract(p);
 vec3 sum=vec3(0.),front=vec3(0.);float total=0.;
 for(int y=0;y<2;y++)for(int x=0;x<2;x++){
  vec2 uv=(base+vec2(float(x),float(y))+.5)/volumeSize;
  float spatial=(x==0?1.-fraction.x:fraction.x)*(y==0?1.-fraction.y:fraction.y);
  float weight=spatial*exp(-abs(viewDepth(texture(sceneDepth,uv).r)-center)/max(.03,center*.012));
  vec4 beam=texture(volume,uv);
  sum+=beam.rgb*weight;total+=weight;
  float mean=beam.a/max(dot(beam.rgb,vec3(1./3.)),1e-7),width=max(.12,.02*mean);
  front+=beam.rgb*spatial*smoothstep(mean-width,mean+width,center);
 }
 return total>.00001?sum/total:front;
}
void main(){
 vec4 color=texture(sceneColor,vUv);
 if(amount<=0.){compositeOutput=color;return;}
 vec4 farView=inverseProjection*vec4(vUv*2.-1.,1.,1.);farView/=farView.w;
 vec3 ray=normalize((cameraWorld*farView).xyz-eye);
 float depth=texture(sceneDepth,vUv).r;
 vec4 surfaceView=inverseProjection*vec4(vUv*2.-1.,depth*2.-1.,1.);surfaceView/=surfaceView.w;
 vec3 surfaceWorld=(cameraWorld*surfaceView).xyz;
 vec3 safe=vec3(abs(ray.x)<1e-7?1e-7:ray.x,abs(ray.y)<1e-7?1e-7:ray.y,abs(ray.z)<1e-7?1e-7:ray.z);
 vec3 a=(vec3(-room.x*.5,0.,-room.z*.5)-eye)/safe,b=(vec3(room.x*.5,room.y,room.z*.5)-eye)/safe;
 vec3 lo=min(a,b),hi=max(a,b);
 float start=max(0.,max(max(lo.x,lo.y),lo.z)),finish=min(min(min(hi.x,hi.y),hi.z),length(surfaceWorld-eye));
 if(finish<=start){compositeOutput=color;return;}
 // Interleaved gradient noise spreads the tap offsets evenly across
 // neighbouring pixels, so eight taps read as a fine dither, not grain.
 float stepSize=(finish-start)/8.,jitter=fract(52.9829189*fract(dot(gl_FragCoord.xy,vec2(.06711056,.00583715))));
 vec3 radiance=vec3(0.);float transmission=1.;
 for(int i=0;i<8;i++){
  vec3 p=eye+ray*(start+(float(i)+jitter)*stepSize);
  vec3 uvw=vec3(p.x/room.x+.5,p.y/room.y,p.z/room.z+.5);
  float density=amount*texture(densityTexture,clamp(uvw,vec3(0.),vec3(1.))).r;
  float segment=fogTransmission(extinctionPerM,density,stepSize);
  vec3 ambient=mix(ambientGround,ambientSky,.65+.15*clamp(p.y/room.y,0.,1.));
  radiance+=transmission*(1.-segment)*.92*ambient;
  transmission*=segment;
 }
 compositeOutput=vec4(color.rgb*transmission+radiance+beams(depth),color.a);
}`;

const now = () => globalThis.performance?.now?.() ?? Date.now();
// A comparison texture that never shadows: every shadow sampler needs one bound.
export const emptyShadow = () => {
  const texture = new THREE.DataTexture(new Uint32Array([0xffffffff]), 1, 1, THREE.DepthFormat, THREE.UnsignedIntType);
  texture.internalFormat = 'DEPTH_COMPONENT24'; texture.compareFunction = THREE.LessEqualCompare;
  texture.minFilter = texture.magFilter = THREE.LinearFilter;
  texture.needsUpdate = true; return texture;
};

function densityTexture(field) {
  const texture = new THREE.Data3DTexture(new Uint16Array(field.data.length), ...field.grid);
  return Object.assign(texture, {format: THREE.RedFormat, type: THREE.HalfFloatType, internalFormat: 'R16F',
    minFilter: THREE.LinearFilter, magFilter: THREE.LinearFilter, unpackAlignment: 1});
}

export class VolumetricFog {
  constructor(renderer, { quality = 'desktop' } = {}) {
    if (!FOG_QUALITY[quality]) throw new Error('Unknown fog quality');
    this.renderer = renderer; this.quality = quality; this.budget = FOG_QUALITY[quality]; this.disposed = false;
    this.field = new FogField({ grid: this.budget.grid }); this.field.burst(); this.amount = 1;
    this.density = densityTexture(this.field);
    this.packed = this.density.image.data;
    this.dummyShadow = emptyShadow();
    this.target = new THREE.WebGLRenderTarget(1, 1, { type: THREE.HalfFloatType, format: THREE.RGBAFormat,
      depthBuffer: false, stencilBuffer: false, minFilter: THREE.LinearFilter, magFilter: THREE.LinearFilter });
    this.lights = []; this.updateMs = 0; this.uploads = 0; this.width = 1; this.height = 1;
    // The box of cells that need the march (`upload`), and whether to use it.
    this.plumeMin = new THREE.Vector3(1, 1, 1); this.plumeMax = new THREE.Vector3(-1, -1, -1); this.localMarch = true;
    const vectors = n => Array.from({ length: n }, () => new THREE.Vector3());
    this.uniforms = {
      sceneDepth: { value: null }, densityTexture: { value: this.density }, inverseProjection: { value: new THREE.Matrix4() },
      cameraWorld: { value: new THREE.Matrix4() }, eye: { value: new THREE.Vector3() }, room: { value: new THREE.Vector3(...this.field.room) },
      detailMin: {value: new THREE.Vector3()}, detailMax: {value: new THREE.Vector3()},
      plumeMin: {value: new THREE.Vector3(-1e9, -1e9, -1e9)}, plumeMax: {value: new THREE.Vector3(1e9, 1e9, 1e9)},
      amount: { value: this.amount }, time: { value: 0 }, mixedDensity:{value:0}, extinctionPerM:{value:DEFAULT_EXTINCTION_PER_M}, raySteps: { value: this.budget.steps }, lightCount: { value: 0 },
      lightPosition: { value: vectors(16) }, lightDirection: { value: vectors(16) }, lightColor: { value: vectors(16) },
      lightShape: { value: vectors(16) }, lightShadow: { value: new Int32Array(16).fill(-1) },
      lightProfile: {value: Array.from({length:16}, () => new THREE.Vector4())},
      lightStart: { value: new Float32Array(16) },
      ambientSky: { value: new THREE.Vector3() }, ambientGround: { value: new THREE.Vector3() },
      shadowMatrix: { value: Array.from({ length: 4 }, () => new THREE.Matrix4()) },
      shadowTexel: { value: Array.from({ length: 4 }, () => new THREE.Vector2(1, 1)) }, shadowBias: { value: new Float32Array(4) }
    };
    for (let i = 0; i < 4; i++) this.uniforms[`shadow${i}`] = { value: this.dummyShadow };
    this.compositeUniforms = { ...this.uniforms, sceneColor: { value: null }, volume: { value: this.target.texture },
      volumeSize: { value: new THREE.Vector2(1, 1) }, nearPlane: { value: 0.08 }, farPlane: { value: 80 }, beamLayer: { value: false } };
    const material = (fragmentShader, uniforms) => new THREE.ShaderMaterial({ vertexShader: vertex, fragmentShader, uniforms,
      glslVersion: THREE.GLSL3, depthTest: false, depthWrite: false, blending: THREE.NoBlending, toneMapped: false });
    this.volumeMaterial = material(FOG_FRAGMENT, this.uniforms);
    this.compositeMaterial = material(FOG_COMPOSITE_FRAGMENT, this.compositeUniforms);
    this.hazeMaterial = material(HAZE_COMPOSITE_FRAGMENT, this.compositeUniforms);
    // `mode` is the tier's; `path` is what this frame draws. An even room has
    // nothing to march: with `evenPath` it takes the haze path on every tier.
    // The owner turns that on when its render overlay draws the beams, which
    // the haze composite does not.
    this.mode = this.budget.mode || 'raymarch'; this.evenPath = false; this.path = this.mode;
    this.quad = new THREE.Mesh(new THREE.PlaneGeometry(2, 2), this.volumeMaterial); this.quad.frustumCulled = false;
    this.scene = new THREE.Scene(); this.scene.add(this.quad); this.camera = new THREE.Camera();
    this.upload();
  }

  upload() {
    const [nx, ny, nz] = this.field.grid, [rx, ry, rz] = this.field.room;
    const mixed = this.mixedDensity;
    // Positive half-floats retain numeric order. Comparing packed values also
    // conservatively includes cells rounded onto the detail threshold.
    const threshold = THREE.DataUtils.toHalfFloat(mixed + .22), plume = THREE.DataUtils.toHalfFloat(mixed + PLUME_DENSITY);
    // Cell bounds of the detail box [0..5] and of the plume box [6..11].
    const b = [nx, ny, nz, -1, -1, -1, nx, ny, nz, -1, -1, -1];
    for (let i = 0; i < this.packed.length; i++) {
      const packed = THREE.DataUtils.toHalfFloat(Math.min(65504,this.field.data[i]));
      this.packed[i] = packed;
      if (packed < plume) continue;
      const x = i % nx, y = Math.floor(i / nx) % ny, z = Math.floor(i / (nx * ny));
      for (let o = packed < threshold ? 6 : 0; o <= 6; o += 6) {
        if (x < b[o]) b[o] = x; if (y < b[o + 1]) b[o + 1] = y; if (z < b[o + 2]) b[o + 2] = z;
        if (x > b[o + 3]) b[o + 3] = x; if (y > b[o + 4]) b[o + 4] = y; if (z > b[o + 5]) b[o + 5] = z;
      }
    }
    // One whole cell of padding exceeds the trilinear filter's half-cell
    // support beyond a cell boundary. Empty bounds disable subdivision, and
    // an empty plume box leaves no ray to march with lights.
    const box = (o, lower, upper) => {
      if (b[o + 3] < 0) { lower.set(1, 1, 1); upper.set(-1, -1, -1); return; }
      lower.set((Math.max(0, b[o] - 1) / nx - .5) * rx, Math.max(0, b[o + 1] - 1) / ny * ry,
        (Math.max(0, b[o + 2] - 1) / nz - .5) * rz);
      upper.set((Math.min(nx, b[o + 3] + 2) / nx - .5) * rx, Math.min(ny, b[o + 4] + 2) / ny * ry,
        (Math.min(nz, b[o + 5] + 2) / nz - .5) * rz);
    };
    box(0, this.uniforms.detailMin.value, this.uniforms.detailMax.value);
    box(6, this.plumeMin, this.plumeMax);
    this.density.needsUpdate = true; this.uploads++;
  }
  setQuality(quality) {
    const budget = FOG_QUALITY[quality];
    if (!budget) throw new Error('Unknown fog quality');
    if (this.disposed || this.quality === quality) return;
    if (budget.grid.every((n, i) => n === this.budget.grid[i])) {
      this.quality = quality; this.budget = budget; this.mode = budget.mode || 'raymarch';
      this.uniforms.raySteps.value = budget.steps; return;
    }
    const field = new FogField({grid: budget.grid});
    field.copyFrom(this.field);
    const density = densityTexture(field);
    this.density.dispose();
    this.field = field; this.density = density; this.packed = density.image.data;
    this.quality = quality; this.budget = budget; this.mode = budget.mode || 'raymarch';
    // The linked programs use uniform step counts and texture bindings.
    this.uniforms.densityTexture.value = density;
    this.uniforms.raySteps.value = budget.steps;
    this.upload();
  }
  setRoom(room) {
    if (!this.field.setRoom(room)) return;
    this.uniforms.room.value.fromArray(room);
    if (this.showAtmosphere) {
      this.showAtmosphere.suspend();
      this.field.clear();
    } else {
      this.field.burst();
    }
    this.upload();
  }
  get extinctionPerM() {return this.showAtmosphere?.extinctionPerM ?? DEFAULT_EXTINCTION_PER_M;}
  // The even background a plume stands out from: the host's mixed room, or
  // the lowest density of the preview-only field.
  get mixedDensity() {return this.showAtmosphere ? this.showAtmosphere.sample?.['mixed-density'] || 0 : this.field.floor;}
  // One density everywhere: no plume in the air, from the host or the preview.
  get even() {return this.showAtmosphere ? Boolean(this.showAtmosphere.sample) && !this.showAtmosphere.plume : this.field.settled;}
  setAmount(amount) { if (!Number.isFinite(amount)) throw new Error('Invalid fog amount'); this.amount = Math.max(0, Math.min(1, amount)); }
  setAmbient({color, intensity = 0, groundColor = color} = {}) {
    if (!Number.isFinite(intensity) || intensity < 0) throw new Error('Invalid atmosphere ambient intensity');
    const set = (uniform, value) => {
      if (!value) return uniform.value.set(0, 0, 0);
      if (![value.r, value.g, value.b].every(v => Number.isFinite(v) && v >= 0)) throw new Error('Invalid atmosphere ambient color');
      uniform.value.set(value.r, value.g, value.b).multiplyScalar(intensity);
    };
    set(this.uniforms.ambientSky, color); set(this.uniforms.ambientGround, groundColor);
  }
  setAtmosphere(identity, sample) {
    if (sample != null) {
      if (!this.showAtmosphere) {this.showAtmosphere = new ShowAtmosphere(); this.field.clear(0); this.upload();}
      this.showAtmosphere.accept(identity,sample);
    } else if (this.showAtmosphere) {
      this.showAtmosphere = null;
      this.field.clear(this.field.initialHaze); this.field.burst(); this.upload();
    }
  }
  // Preview-only fog. A rig with profiled foggers makes its own through DMX.
  burst(options = FOG_PUMP) {
    if (this.showAtmosphere) return false;
    this.field.burst(options); return true;
  }
  setSize(width, height) {
    if (![width, height].every(v => Number.isFinite(v) && v > 0)) return;
    const scale = fogRasterScale(width, height, this.budget);
    this.width = Math.max(1, Math.floor(width * scale)); this.height = Math.max(1, Math.floor(height * scale));
    this.sceneWidth = width; this.sceneHeight = height;
    this.target.setSize(this.width, this.height); this.compositeUniforms.volumeSize.value.set(this.width, this.height);
  }
  // `calm` (reduced motion) animates no plume: host parcels hold still and
  // preview-only fog joins the even haze at once.
  update(dt, lights = [], calm = false) {
    if (this.disposed) return;
    const start = now();
    // The march lights at most sixteen spots; the haze path leaves every beam to the overlay.
    this.lights = this.choosePath() === 'haze' ? [] : lights.slice(0, 16);
    this.field.calm = calm && !this.showAtmosphere;
    const changed = this.showAtmosphere ? this.showAtmosphere.paint(this.field, calm ? 0 : dt) : this.field.advance(dt);
    if (changed) this.upload();
    this.updateMs = now() - start;
  }
  // Builds every program the fog can switch to before its first frame, in
  // parallel where the driver can: the path changes in the middle of a show,
  // and a first-use compile would stall that frame.
  warm() {
    if (this.disposed) return;
    const renderer = this.renderer, previous = renderer.getRenderTarget(), material = this.quad.material;
    try {
      // Program variants follow the kind of target; the fog only draws into render targets.
      renderer.setRenderTarget(this.target);
      for (const each of this.mode === 'haze' ? [this.hazeMaterial] : [this.volumeMaterial, this.compositeMaterial, this.hazeMaterial]) {
        this.quad.material = each; renderer.compile(this.scene, this.camera);
      }
    } finally { this.quad.material = material; renderer.setRenderTarget(previous); }
  }
  // Decides this frame's path from the fog as it stands before the frame's
  // step, so an owner can light the frame to match first. A field that evens
  // out during the step is marched once more, which looks the same.
  choosePath() { return this.path = this.mode === 'haze' || (this.evenPath && this.even) ? 'haze' : 'raymarch'; }
  // The box this frame marches with lights, for the march and for the
  // overlay's beams (`plumeShareGLSL`): the plume's when the owner draws the
  // beams outside it, none on the haze path, else the whole room.
  marchBox() {
    const lower = this.uniforms.plumeMin.value, upper = this.uniforms.plumeMax.value;
    if (this.path === 'haze') { lower.set(1, 1, 1); upper.set(-1, -1, -1); }
    else if (this.evenPath && this.localMarch) { lower.copy(this.plumeMin); upper.copy(this.plumeMax); }
    else { lower.set(-1e9, -1e9, -1e9); upper.set(1e9, 1e9, 1e9); }
    return {min: lower, max: upper};
  }
  // `overlay(target)` may add radiance (faked beams) into the reduced-raster
  // fog target before the depth-aware composite; it returns true if it drew.
  render(sceneTarget, camera, outputTarget = null, overlay = null) {
    if (this.disposed) return;
    if (!sceneTarget?.depthTexture || !sceneTarget?.texture) throw new Error('Fog requires opaque scene color and depth');
    const renderer = this.renderer, previousTarget = renderer.getRenderTarget(), autoClear = renderer.autoClear;
    const u = this.uniforms, c = this.compositeUniforms;
    u.sceneDepth.value = sceneTarget.depthTexture; u.inverseProjection.value.copy(camera.projectionMatrixInverse);
    u.cameraWorld.value.copy(camera.matrixWorld); u.eye.value.setFromMatrixPosition(camera.matrixWorld);
    this.marchBox();
    const atmosphere = this.showAtmosphere;
    const visibleAmount = atmosphere && !atmosphere.plume && !atmosphere.sample?.['mixed-density'] ? 0 : this.amount;
    u.extinctionPerM.value = this.extinctionPerM;
    u.mixedDensity.value = this.mixedDensity;
    u.amount.value = visibleAmount; u.time.value = this.field.time; u.lightCount.value = this.lights.length;
    u.lightShadow.value.fill(-1); let shadows = 0;
    for (let slot = 0; slot < 4; slot++) u[`shadow${slot}`].value = this.dummyShadow;
    this.lights.forEach((light, i) => {
      u.lightPosition.value[i].copy(light.virtualPosition || light.position); u.lightDirection.value[i].copy(light.direction).normalize();
      u.lightColor.value[i].set(light.color.r, light.color.g, light.color.b);
      u.lightShape.value[i].set(Math.cos(light.angle), Math.max(0, light.intensity ?? 1), Math.max(0, light.distance ?? 0));
      const penumbra = Math.max(0, Math.min(1, light.penumbra ?? .55));
      const haloAngle = Math.max(light.angle, Math.min(1.54, light.angle + .23));
      const tangent = Math.tan(light.angle);
      u.lightProfile.value[i].set(Math.cos(light.angle * (1 - penumbra)), tangent,
        Math.tan(haloAngle) - tangent, Math.cos(haloAngle));
      u.lightStart.value[i] = Math.max(0, light.apexDistance ?? 0);
      if (light.shadow?.map?.depthTexture && shadows < this.budget.shadows) {
        if (light.shadow.map.depthTexture.compareFunction !== THREE.LessEqualCompare)
          throw new Error('Fog requires forward-depth PCF comparison shadow textures');
        const slot = shadows++; u.lightShadow.value[i] = slot;
        u[`shadow${slot}`].value = light.shadow.map.depthTexture;
        u.shadowMatrix.value[slot].copy(light.shadow.matrix);
        u.shadowTexel.value[slot].set(1 / light.shadow.map.width, 1 / light.shadow.map.height);
        u.shadowBias.value[slot] = light.shadow.bias ?? -0.0002;
      }
    });
    this.shadowCount = shadows;
    this.visibleAmount = visibleAmount;
    c.sceneColor.value = sceneTarget.texture; c.sceneDepth.value = sceneTarget.depthTexture;
    c.nearPlane.value = camera.near; c.farPlane.value = camera.far; c.amount.value = visibleAmount;
    try {
      renderer.autoClear = true;
      if (this.path === 'haze') {
        c.beamLayer.value = false;
        if (visibleAmount > 0 && overlay) {
          const clear = renderer.getClearColor(new THREE.Color()), alpha = renderer.getClearAlpha();
          // Alpha starts at zero: the beams sum their depth into it.
          renderer.setClearColor(0x000000, 0); renderer.setRenderTarget(this.target); renderer.clear(true, false, false);
          renderer.setClearColor(clear, alpha);
          c.beamLayer.value = Boolean(overlay(this.target));
        }
        renderer.setRenderTarget(outputTarget); this.quad.material = this.hazeMaterial; renderer.render(this.scene, this.camera);
      } else {
        if (visibleAmount > 0) {
          renderer.setRenderTarget(this.target); this.quad.material = this.volumeMaterial; renderer.render(this.scene, this.camera);
          overlay?.(this.target);
        }
        renderer.setRenderTarget(outputTarget); this.quad.material = this.compositeMaterial; renderer.render(this.scene, this.camera);
      }
    } finally { renderer.setRenderTarget(previousTarget); renderer.autoClear = autoClear; }
  }
  stats() {
    const {min, max} = this.marchBox();
    return { quality: this.quality, mode: this.mode, path: this.path,
    // What is marched with lights: the whole room, a plume's box, or nothing.
    march: min.x > max.x ? 'none' : min.x < -1e8 ? 'room' : {min: min.toArray(), max: max.toArray()}, targetSize: this.path === 'haze' ? [this.sceneWidth, this.sceneHeight] : [this.width, this.height], raySteps: this.path === 'haze' ? 8 : this.budget.steps,
    lightCount: this.lights.length, shadowCount: this.shadowCount ?? 0, cpuUpdateMs: this.updateMs, uploads: this.uploads, atmosphere:this.showAtmosphere?.stats(), ...this.field.stats() }; }
  dispose() {
    if (this.disposed) return; this.disposed = true;
    this.target.dispose(); this.density.dispose(); this.dummyShadow.dispose();
    this.volumeMaterial.dispose(); this.compositeMaterial.dispose(); this.hazeMaterial.dispose(); this.quad.geometry.dispose(); this.scene.clear(); this.lights = [];
  }
}
