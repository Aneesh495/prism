"use strict";
const $=id=>document.getElementById(id);
let data,mask=0,previous=new Set();
const pos={1:[45,90],2:[170,90],3:[300,90],4:[430,90],5:[555,90]};
const svgNS="http://www.w3.org/2000/svg";
function svg(tag,attrs={},value){const n=document.createElementNS(svgNS,tag);for(const [k,v]of Object.entries(attrs))n.setAttribute(k,String(v));if(value!==undefined)n.textContent=value;return n;}
function show(){
 const s=data.states[mask];if(!s||s.mask!==mask)throw Error("Missing actual native state");
 for(const b of $("edges").querySelectorAll("button"))b.setAttribute("aria-pressed",String(Boolean(mask&(1<<Number(b.dataset.bit)))));
 const arrows=$("arrows");arrows.replaceChildren();
 for(const [a,b] of s.edges){const [x,y]=pos[a],[x2,y2]=pos[b];const skip=b-a>1,curve=skip?Math.min(82,24*(b-a)):0;const path=skip?"M "+(x+18)+" "+(y-12)+" Q "+((x+x2)/2)+" "+(y-curve)+ " "+(x2-18)+" "+(y-12):"M "+(x+22)+" "+y+" L "+(x2-22)+" "+y;arrows.append(svg("path",{d:path,fill:"none",stroke:"#8cf0d7","stroke-width":3,"marker-end":"url(#arrow)"}));}
 const vertices=$("vertices");vertices.replaceChildren();for(const [k,[x,y]]of Object.entries(pos)){vertices.append(svg("circle",{cx:x,cy:y,r:20,fill:"#203b42",stroke:"#8cf0d7","stroke-width":2}),svg("text",{x,y:y+5,fill:"#fff","text-anchor":"middle"},k));}
 const current=new Set(s.reachable.map(p=>p.join(",")));$("pairs").textContent=String(current.size);$("delta").textContent=[...current].filter(x=>!previous.has(x)).length+" / "+[...previous].filter(x=>!current.has(x)).length;previous=current;
 $("status").textContent=s.edges.length+" directed edges · recorded state "+mask+" of 31";
 const table=document.createElement("table");const header=document.createElement("tr");const blank=document.createElement("th");blank.textContent="From";header.append(blank);for(let j=1;j<=5;j++){const th=document.createElement("th");th.scope="col";th.textContent=j;header.append(th);}table.append(header);
 for(let a=1;a<=5;a++){const row=document.createElement("tr");const h=document.createElement("th");h.scope="row";h.textContent=a;row.append(h);for(let b=1;b<=5;b++){const td=document.createElement("td");const yes=current.has(a+","+b);td.dataset.pair=a+","+b;td.textContent=yes?"yes":"–";td.className=yes?"yes":"no";row.append(td);}table.append(row);}
 $("matrix").replaceChildren(table);$("relation").textContent=s.reachable.map(p=>"tc("+p.join(", ")+").").join("\n")||"Empty relation";
}
async function start(){try{const r=await fetch("./capture.json");if(!r.ok)throw Error("Missing native capture");data=await r.json();if(data.states.length!==32)throw Error("Wrong finite state space");
 data.optional.forEach(([a,b],i)=>{const button=document.createElement("button");button.type="button";button.dataset.bit=i;button.textContent=a+" → "+b;button.onclick=()=>{mask^=1<<i;show();};$("edges").append(button);});
 $("reset").disabled=false;$("reset").onclick=()=>{mask=0;show();};$("source").textContent="Source commit: "+data.source_commit;show();}catch(e){$("error").hidden=false;$("error").textContent="The native evidence failed to load. No alternate graph result is displayed.";}}
start();