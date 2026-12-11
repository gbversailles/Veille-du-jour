// Tests de non-régression de posologie.html (Node + jsdom).
// Installation : npm i jsdom@24      Lancement : node tests/regression.js posologie.html
const {JSDOM,VirtualConsole}=require('jsdom'); const fs=require('fs');
const fichier=process.argv[2]||'posologie.html', html=fs.readFileSync(fichier,'utf8'), erreurs=[], echecs=[];
const vc=new VirtualConsole(); vc.on('jsdomError',e=>erreurs.push(e.message));
function page(mol){ const W=new JSDOM(html,{runScripts:'dangerously',pretendToBeVisual:true,virtualConsole:vc,url:'https://x/posologie.html'+(mol?'?mol='+mol:'')}).window, D=W.document, $=id=>D.getElementById(id);
  const val=(id,v)=>{ $(id).value=String(v); $(id).dispatchEvent(new W.Event('input')); }, vis=s=>{ const e=D.querySelector(s); return e&&!e.closest('[hidden]'); };
  return {W,D,$,val,vis}; }
function ok(cond,lib){ console.log((cond?'OK    ':'ÉCHEC ')+lib); if(!cond) echecs.push(lib); }
// 1. conversion des modèles R
{ const {W}=page(); ok(W.ERREURS_CONVERSION.length===0, 'conversion des '+W.MODELES_PK.length+' modèles sans erreur'); }
// 2. cas de référence (valeurs validées contre l'ancienne appli)
{ const {W,D,$,val}=page('cefotaxime'); D.querySelector('[data-mode="heures"]').click(); D.querySelector('[data-sexe="F"]').click(); val('age',67); val('poids',69.5);
  for (const t of [0,8,16]) { val('d-temps',t); val('d-dose',1000); val('d-duree',1); val('d-cov',180); $('ajouter-dose').click(); }
  val('c-temps',24.5); val('c-conc',8); $('ajouter-conc').click(); val('cible-stp-val',25); $('plie-precis').open=true; val('n-duree',24); val('n-dose-temps',24.5); val('n-plvt-temps',48.5); $('calculer-stp').click();
  ok(/Administrer 2960 mg/.test($('reco-stp').textContent), 'céfotaxime Swartling (STP précis) = 2960 mg');
  const P=page('linezolide'); P.W.ADAPTATION.reprendre(JSON.parse(JSON.stringify(W.ADAPTATION.instantane('VB cefotaxime'))));
  ok(/Administrer 2960 mg/.test(P.$('reco-stp').textContent) && P.$('molecule').value==='cefotaxime' && /identiques/.test(P.$('bandeau-sauvegarde').textContent), 'céfotaxime repris depuis une sauvegarde = 2960 mg'); }
{ const {D,$,val}=page('linezolide_po'); D.querySelector('.onglet[data-onglet="priori"]').click(); D.querySelector('[data-sexe="H"]').click(); val('age',88); val('poids',86.5); val('taille',170); val('p-cov',51); val('cible-priori-val',5.6);
  $('plie-precis-priori').open=true; val('p-freq',2); val('p-temps',48); $('calculer-priori').click();
  ok(/Administrer 596 mg/.test($('reco-priori').textContent), 'linézolide per os (a priori précis) = 596 mg'); }
const repris=[];
// 3. toutes les molécules : STP, a priori, autres intervalles, intervalle libre, prolongation
{ const {W}=page(); for (const k of Object.keys(W.MOLECULES_PK)) { const {W:Wk,D,$,val,vis}=page(k), c=Wk.MOLECULES_PK[k];
  D.querySelector('[data-mode="heures"]').click(); if (vis('[data-sexe="H"]')) D.querySelector('[data-sexe="H"]').click();
  for (const [i,v] of [['age',60],['poids',70],['taille',170]]) if (vis('#'+i)) val(i,v); D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click());
  const cv={CREAT:80,CLCR:80,CRP:40}[c.covariable.cle]||35;
  val('d-temps',0); val('d-dose',500); if (vis('#d-duree')) val('d-duree',0.5); if (vis('#d-cov')) val('d-cov',cv); $('ajouter-dose').click(); val('d-temps',12); val('d-dose',500); $('ajouter-dose').click();
  val('c-temps',23.5); val('c-conc',c.ymin); $('ajouter-conc').click(); $('calculer-stp').click(); const t1=$('toast').textContent;
  if ($('plus-int')) $('plus-int').click(); if ($('int-perso')) { val('int-perso',30); $('int-perso').dispatchEvent(new Wk.Event('change')); } $('prolonger-stp').click();
  const s1=$('qualite-stp').textContent+$('schemas-stp').textContent;
  D.querySelector('.onglet[data-onglet="priori"]').click(); if (vis('#p-cov')) val('p-cov',cv); $('calculer-priori').click(); $('prolonger-priori').click();
  ok(/terminé/.test(t1) && /terminé/.test($('toast').textContent) && !/NaN|undefined/.test(s1+$('schemas-priori').textContent), k+' : STP et a priori');
  // sauvegarde puis reprise dans une page neuve : mêmes résultats recalculés
  const sv=JSON.parse(JSON.stringify(Wk.ADAPTATION.instantane('test '+k))); const P=page(k==='cefotaxime'?'vancomycine':'cefotaxime'); P.W.ADAPTATION.reprendre(sv);
  if (!/identiques/.test(P.$('bandeau-sauvegarde').textContent)) repris.push(k+' ('+P.$('bandeau-sauvegarde').textContent.slice(0,120)+')'); } }
ok(repris.length===0, 'sauvegarde puis reprise identique, pour toutes les molécules'+(repris.length?' : '+repris.join(' | '):''));
// 3 bis. équilibre prérempli, section « précis » comme interrupteur, courbes du mode précis, graphique a priori de la dalbavancine
{ const {D,$,val}=page('cefotaxime'); D.querySelector('[data-mode="heures"]').click(); D.querySelector('[data-sexe="F"]').click(); val('age',67); val('poids',69.5);
  val('d-temps',0); val('d-dose',1000); val('d-duree',1); val('d-cov',180); $('ajouter-dose').click(); val('c-temps',7.5); val('c-conc',8); $('ajouter-conc').click();
  $('mettre-equilibre').click();
  ok($('eq-dose').value==='1000' && $('eq-duree').value==='1' && $('eq-nb').value==='5', 'équilibre prérempli (dose et durée de la dose saisie, 5 doses)');
  val('n-plvt-temps',32); $('calculer-stp').click();
  ok(!/Administrer/.test($('reco-stp').textContent), 'section « précis » refermée : schémas à l’équilibre seulement');
  $('plie-precis').open=true; val('n-duree',1); val('n-dose-temps',8); $('calculer-stp').click();
  ok(/Administrer/.test($('reco-stp').textContent) && /Sans nouvelle dose/.test($('graphe-stp').textContent), 'section « précis » ouverte : dose calculée et courbe « Sans nouvelle dose »'); }
{ const {D,$,val}=page('cefotaxime'); ok(/^\d{4}-\d{2}-\d{2}$/.test($('n-plvt-date').value) && $('n-plvt-date').value===$('n-dose-date').value, 'nouvelle posologie : dates du jour préremplies'); }
{ const {W,D,$,val,vis}=page('dalbavancine'); D.querySelector('.onglet[data-onglet="priori"]').click(); D.querySelector('[data-sexe="H"]').click(); val('age',60); val('poids',70);
  D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click()); if (vis('#p-cov')) val('p-cov',80); $('calculer-priori').click();
  const t=$('graphe-priori').textContent; ok(/Temps \(jours\)/.test(t) && Math.max(...(t.match(/\d+/g)||[0]).map(Number))>=42, 'dalbavancine a priori : graphique sur plusieurs administrations (axe en jours)'); }
// 3 ter. graphique : seule la proposition la plus proche est cochée ; aucun schéma retenu ; estimation non fiable
function cefo(concs, cible) { const P=page('cefotaxime'), {D,$,val}=P; D.querySelector('[data-mode="heures"]').click(); D.querySelector('[data-sexe="F"]').click(); val('age',67); val('poids',69.5);
  for (const t of [0,8,16]) { val('d-temps',t); val('d-dose',1000); val('d-duree',1); val('d-cov',180); $('ajouter-dose').click(); }
  for (const [t,c] of concs) { val('c-temps',t); val('c-conc',c); $('ajouter-conc').click(); } val('cible-stp-val',cible); $('calculer-stp').click(); return P; }
{ const {D,$}=cefo([[24.5,8]],25), coches=[...D.querySelectorAll('#schemas-stp [data-sch]')].filter(x=>x.checked);
  ok(coches.length===1 && /la plus proche/.test($('schemas-stp').textContent) && [...D.querySelectorAll('#schemas-stp tr.ecarte')].every(x=>x.hidden), 'une seule proposition tracée par défaut, schémas non retenus repliés'); }
{ const {D}=cefo([[24.5,8]],78), enc=D.querySelector('#schemas-stp .reco').textContent;
  ok(/7000 mg \/ 24 h/.test(enc) && /2000 mg × 6\/j/.test(enc) && !/dose max|toxique/.test(enc), 'cible inatteignable (au-dessus du seuil toxique) : schémas dans la zone proposés, sans dépasser la dose max'); }
{ const {D,$,val}=page('linezolide_po'); D.querySelector('[data-mode="heures"]').click(); D.querySelector('[data-sexe="H"]').click(); val('age',40); val('poids',70); val('taille',175);
  D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click()); val('d-temps',0); val('d-dose',600); val('d-cov',60); $('ajouter-dose').click(); val('c-temps',12); val('c-conc',60); $('ajouter-conc').click(); $('calculer-stp').click();
  const enc=D.querySelector('#schemas-stp .reco'); ok(/Aucun schéma/.test(enc.textContent) && /rouge/.test(enc.style.borderColor) && !/Schéma le plus proche/.test(enc.textContent), 'aucun schéma possible (linézolide toxique même espacé) : encadré rouge, rien de toxique proposé'); }
{ const {D,$}=cefo([[9.5,60],[15.5,3]],25), enc=D.querySelector('#schemas-stp .reco');
  ok(/Estimation non fiable/.test(enc.textContent) && /rouge/.test(enc.style.borderColor), 'concentrations éloignées de la prédiction : estimation signalée non fiable'); }
{ const {D}=cefo([[24.5,8]],69), enc=D.querySelector('#schemas-stp .reco').textContent;
  ok(/8000 mg \/ 24 h/.test(enc) && /un peu sous la cible/.test(enc) && /2000 mg × 6\/j/.test(enc) && /Garder 1000 mg/.test(enc), 'céfotaxime cible 69 : 8 g/24 h (un peu sous la cible) et schémas dans la zone proposés'); }
{ const {D,$,val}=page('amoxicilline'); D.querySelector('[data-mode="heures"]').click(); D.querySelectorAll('[data-sexe="H"]').forEach(b=>b.click()); val('age',60); val('poids',75); val('taille',175);
  D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click()); val('d-temps',0); val('d-dose',5000); val('d-duree',24); val('d-cov',80); $('ajouter-dose').click();
  val('c-temps',24); val('c-conc',60); $('ajouter-conc').click(); val('cible-stp-val',40); $('calculer-stp').click();
  const coches=[...D.querySelectorAll('#schemas-stp [data-sch]')].filter(x=>x.checked).map(x=>x.dataset.sch);
  ok(coches.join()==='cont' && /reste en perfusion continue/.test($('schemas-stp').textContent), 'patient en continu (amoxicilline 5 g/24 h) : la perfusion continue est la proposition tracée'); }
{ const {D}=cefo([[24.5,8]],60), enc=D.querySelector('#schemas-stp .reco').textContent;
  ok(/7000 mg \/ 24 h/.test(enc) && !/un peu sous la cible/.test(enc), 'cible à la borne haute : propositions dans la zone acceptées sous la cible, sans alerte'); }
{ const {$}=cefo([[24.5,8]],25); ok(!/non fiable/.test($('schemas-stp').textContent), 'ajustement correct : pas d’alerte de fiabilité'); }
// 3 quater. alerte orange entre 20 et 50 % ; clozapine en µg/L
{ const {D,$,val}=page('vancomycine'); D.querySelector('[data-mode="heures"]').click(); val('poids',75); D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click());
  for (const t of [0,12]) { val('d-temps',t); val('d-dose',1000); val('d-duree',1); val('d-cov',70); $('ajouter-dose').click(); } val('c-temps',23.5); val('c-conc',8); $('ajouter-conc').click(); $('calculer-stp').click();
  const enc=D.querySelector('#schemas-stp .reco'); ok(/avec prudence/.test(enc.textContent) && !/non fiable/.test(enc.textContent), 'écart de 20 à 50 % : alerte orange « à interpréter avec prudence »'); }
{ const {W}=page('clozapine'); ok(W.MOLECULES_PK.clozapine.unite==='µg/L' && W.MOLECULES_PK.clozapine.ymin===200, 'clozapine en µg/L (zone 200–600)'); }
{ const {D,$,val}=page('vancomycine'); D.querySelector('[data-mode="heures"]').click(); val('poids',75); D.querySelectorAll('[data-binaire][data-val="0"]').forEach(b=>b.click());
  for (const t of [0,12]) { val('d-temps',t); val('d-dose',1000); val('d-duree',1); val('d-cov',70); $('ajouter-dose').click(); } val('c-temps',23.5); val('c-conc',8); $('ajouter-conc').click(); $('calculer-stp').click();
  const coches=[...D.querySelectorAll('#schemas-stp [data-sch]')].filter(x=>x.checked).map(x=>x.dataset.sch);
  ok(coches.join()==='f12' && /même rythme/.test($('schemas-stp').textContent), 'patient à 1 g × 2/j : proposition tracée au même intervalle (12 h)'); }
// 4. cohérence de l'affichage quand on change de molécule ou de modèle
{ const {W,D,$}=page(); let pb=0;
  for (const k of Object.keys(W.MOLECULES_PK)) { $('molecule').value=k; $('molecule').dispatchEvent(new W.Event('change'));
    for (const o of [...$('modele').options].map(o=>o.value)) { $('modele').value=o; $('modele').dispatchEvent(new W.Event('change'));
      const att=[...new Set(W.MODELES_PK.filter(m=>m.molecule===k&&(o==='moyenne'||m.id===o)).flatMap(m=>m.besoins))].sort().join(',');
      const aff=[...D.querySelectorAll('[data-besoin]')].filter(x=>!x.hidden).map(x=>x.dataset.besoin).sort().join(',');
      if (att!==aff) { pb++; console.log('   écart '+k+' / '+o+' : affiché '+aff+' ≠ attendu '+att); } } }
  ok(pb===0, 'champs patient = covariables du modèle choisi, pour toutes les molécules'); }
ok(erreurs.length===0, 'aucune erreur JavaScript'+(erreurs.length?' : '+erreurs.slice(0,3).join(' | '):''));
console.log(echecs.length ? '\n'+echecs.length+' échec(s)' : '\nTout est OK'); process.exit(echecs.length?1:0);
