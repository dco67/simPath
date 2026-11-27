"""Recette réelle de simPath dans un navigateur neuf. Aucun service externe modifié.
Lancer avec --app, --rscript, --browser et --output si l'environnement n'est pas celui de validation.
Prérequis : Python, playwright (pip install playwright), navigateur Chromium
(python -m playwright install chromium) et installation R des dépendances de simPath.
Exemple depuis la racine : python tests/browser-workflow.py --app . --output /tmp/simpath-browser
Les données de recette sont synthétiques. Le serveur Shiny et le navigateur vivent dans le même processus de test.
"""
import argparse,csv,json,os,random,re,shutil,socket,subprocess,tempfile,time,urllib.request,zipfile
from pathlib import Path
from playwright.sync_api import sync_playwright,expect
APP_DEFAULT=Path(__file__).resolve().parents[1]
p=argparse.ArgumentParser()
p.add_argument('--app',default=str(APP_DEFAULT))
p.add_argument('--rscript',default=os.environ.get('SIMPATH_RSCRIPT', shutil.which('Rscript') or 'Rscript'))
p.add_argument('--browser',default=os.environ.get('SIMPATH_BROWSER'))
p.add_argument('--output',default=None)
a=p.parse_args();APP=Path(a.app).resolve();OUT=Path(a.output or tempfile.mkdtemp(prefix='simpath-browser-')).resolve();OUT.mkdir(parents=True,exist_ok=True)
checks=[];js_errors=[];console_errors=[];bad_responses=[]
def record(name,detail=''):
    checks.append({'test':name,'status':'PASS','detail':detail});print('PASS',name,detail,flush=True)
def seed_id(t):return re.search(r'Identifiant ([0-9a-f]+)',t).group(1)
rng=random.Random(2026);data=[]
for i in range(400):
    x=rng.gauss(0,1);m=.55*x+rng.gauss(0,1);y=.2*x+.6*m+rng.gauss(0,1)
    data.append(['' if i<12 else f'{x:.17g}',f'{m:.17g}','' if 12<=i<24 else f'{y:.17g}'])
csvpath=OUT/'synthetic-missing.csv'
with csvpath.open('w',newline='') as f:
    w=csv.writer(f);w.writerow(['X','M','Y']);w.writerows(data)
sock=socket.socket();sock.bind(('127.0.0.1',0));port=sock.getsockname()[1];sock.close()
log=(OUT/'browser-R.log').open('w')
server=subprocess.Popen([a.rscript,'--vanilla','-e',f'shiny::runApp("{APP.as_posix()}",host="127.0.0.1",port={port},launch.browser=FALSE)'],cwd=APP,stdout=log,stderr=subprocess.STDOUT)
page=None
try:
    url=f'http://127.0.0.1:{port}'
    for _ in range(100):
        try:urllib.request.urlopen(url,timeout=1).close();break
        except Exception:
            if server.poll() is not None:raise RuntimeError('Le serveur Shiny a terminé avant son démarrage.')
            time.sleep(.2)
    else:raise RuntimeError('Délai de démarrage du serveur Shiny dépassé.')
    with sync_playwright() as pw:
        browser=pw.chromium.launch(executable_path=a.browser,headless=True,timeout=20000,args=['--no-sandbox','--disable-dev-shm-usage'])
        context=browser.new_context(viewport={'width':1440,'height':1100},locale='fr-CA',accept_downloads=True)
        page=context.new_page();page.set_default_timeout(20000)
        page.on('pageerror',lambda e:js_errors.append(str(e)))
        page.on('console',lambda m:console_errors.append(m.text) if m.type=='error' else None)
        page.on('response',lambda r:bad_responses.append({'url':r.url,'status':r.status}) if r.status>=400 else None)
        def idle(selector=None):
            page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')",timeout=60000)
            if selector:
                page.wait_for_function("s=>document.querySelector(s)&&!document.querySelector(s).classList.contains('recalculating')",arg=selector,timeout=60000)
        def nav(label):page.get_by_role('tab',name=label,exact=True).click();idle()
        def choose(id,label):
            box=page.locator(f'#{id} + .selectize-control')
            box.locator('.selectize-input').click()
            box.locator('.selectize-dropdown .option').filter(has_text=re.compile('^'+re.escape(label)+'$')).first.click()
            idle()
        def shot(name):
            idle();page.screenshot(path=str(OUT/name),full_page=True)
        def download(id,name):
            with page.expect_download(timeout=60000) as event:page.locator('#'+id).click()
            d=event.value;dest=OUT/name;d.save_as(str(dest));assert dest.stat().st_size>100;return dest
        response=page.goto(url,wait_until='networkidle',timeout=30000)
        assert response.status==200
        nav('Construire et évaluer');expect(page.locator('#etat_donnees')).to_contain_text('Données appliquées')
        idle('#diagramme');initial=page.locator('#etat_donnees').inner_text();initial_id=seed_id(initial)
        assert 'graine 2026' in initial
        shot('01-startup.png');record('Démarrage et rendu desktop',browser.version)
        page.locator('#graine').fill('7');page.locator('#graine').press('Tab')
        expect(page.locator('#etat_donnees')).to_contain_text('non appliqués')
        assert seed_id(page.locator('#etat_donnees').inner_text())==initial_id
        shot('02-pending.png')
        page.locator('#regen').focus();page.keyboard.press('Enter')
        expect(page.locator('#etat_donnees')).to_contain_text('graine 7')
        expect(page.locator('#etat_donnees')).not_to_contain_text('non appliqués');idle('#diagramme')
        id7=seed_id(page.locator('#etat_donnees').inner_text());assert id7!=initial_id
        page.locator('#regen').click();idle('#diagramme')
        assert seed_id(page.locator('#etat_donnees').inner_text())==id7
        record('Graine en attente, application au clavier et reproduction exacte')
        page.locator('#nouveau_tirage').click()
        expect(page.locator('#etat_donnees')).not_to_contain_text(f'Identifiant {id7}');idle('#diagramme')
        new_id=seed_id(page.locator('#etat_donnees').inner_text());new_seed=page.locator('#graine').input_value();assert new_seed!='7'
        page.locator('#regen').click();idle('#diagramme')
        assert seed_id(page.locator('#etat_donnees').inner_text())==new_id
        record('Nouveau tirage et graine réellement renvoyée au client',new_seed)
        nav('Effets indirects');page.locator('#go_eff').click()
        expect(page.locator('#etat_eff')).to_contain_text('Résultat à jour.',timeout=120000);idle('#tab_eff')
        assert page.locator('#tab_eff table').count()==1
        shot('03-bootstrap.png');record('Bootstrap dans le navigateur et tableau courant')
        nav('Rapport');page.locator('#decision_note').fill('Question définie avant les comparaisons. Recette navigateur synthétique.')
        page.locator('#consigner_decision').click();expect(page.locator('#journal_decisions')).to_contain_text('Question définie')
        idle('#rapport');htmlfile=download('dl_rapport','rapport-courant.html');zipfile1=download('dl_dossier','dossier-courant.zip')
        html=htmlfile.read_text();assert 'Intervalles bootstrap percentile :' in html
        with zipfile.ZipFile(zipfile1) as z:
            assert 'projet.json' in z.namelist() and 'rejouer.R' in z.namelist()
            proj=json.loads(z.read('projet.json'));assert proj['data']['data_id'].startswith(new_id)
            assert any('effets' in n for n in z.namelist())
        record('Téléchargement HTML et ZIP avec bootstrap et provenance')
        nav('Construire et évaluer');page.locator('#graine').fill('8');page.locator('#regen').click()
        expect(page.locator('#etat_donnees')).to_contain_text('graine 8');idle('#diagramme')
        nav('Effets indirects');expect(page.locator('#etat_eff')).to_contain_text('recalcul nécessaire')
        idle('#tab_eff');shot('04-bootstrap-stale-before-check.png')
        expect(page.locator('#tab_eff table:visible')).to_have_count(0)
        shot('04-bootstrap-stale.png')
        nav('Rapport');idle('#rapport');stale=download('dl_rapport','rapport-apres-changement.html')
        assert 'Intervalles bootstrap percentile :' not in stale.read_text()
        record('Effets périmés masqués et exclus du téléchargement HTML')
        nav('Construire et évaluer')
        page.locator('input[name="origine"][value="import"]').check()
        page.locator('#csv_donnees').set_input_files(str(csvpath))
        choose('csv_sep','Virgule');choose('csv_dec','Point')
        assert page.locator('#csv_sep').input_value()==',' and page.locator('#csv_dec').input_value()=='.'
        page.locator('#appliquer_import').click()
        expect(page.locator('#etat_donnees')).to_contain_text('3 variables')
        idle();page.get_by_text("Options d'estimation",exact=True).click()
        choose('estimateur','MLR (erreurs-types et test robustes)');choose('manquants','Maximum de vraisemblance (FIML)')
        page.locator('#m_sature').click()
        expect(page.locator('#ajustement')).to_contain_text('MLR',timeout=30000);idle('#diagramme')
        assert 'fiml' in page.locator('#ajustement').inner_text()
        assert page.locator('#coefs table tbody tr').count()==3
        shot('05-csv-mlr-fiml.png');record('CSV avec NA : import contrôlé et modèle MLR/FIML')
        nav('Rapport');idle('#rapport');import_zip=download('dl_dossier','dossier-csv.zip')
        with zipfile.ZipFile(import_zip) as z:
            project_import=json.loads(z.read('projet.json'))
            assert project_import['options']['estimator']=='MLR' and project_import['options']['missing']=='fiml'
            assert not any(n.endswith('effets.csv') for n in z.namelist())
            assert 'paires disponibles' in download('dl_rapport','rapport-csv.html').read_text()
        import_id=project_import['data']['data_id'][:10]
        nav('Construire et évaluer');page.locator('#m_vide').click()
        expect(page.locator('#ajustement')).to_contain_text('Ajoutez au moins une flèche')
        choose('estimateur','ML');choose('manquants','Supprimer les cas incomplets')
        page.get_by_text('Restaurer un dossier (ZIP)',exact=True).click()
        page.locator('#projet_zip').set_input_files(str(import_zip));page.locator('#restaurer_projet').click()
        expect(page.locator('#etat_donnees')).to_contain_text(import_id,timeout=30000)
        expect(page.locator('#coefs table tbody tr')).to_have_count(3,timeout=30000);idle('#diagramme')
        assert page.locator('input[name="origine"][value="import"]').is_checked()
        assert page.locator('#estimateur').input_value()=='MLR' and page.locator('#manquants').input_value()=='fiml'
        shot('06-restored.png');record('Restauration ZIP depuis l’interface et réestimation')
        nav('Effets indirects');expect(page.locator('#etat_eff')).to_contain_text('recalcul nécessaire')
        nav('Répliquer l’étude') if page.get_by_role('tab',name='Répliquer l’étude',exact=True).count() else nav("Répliquer l'étude")
        expect(page.locator('#rep_intro')).to_contain_text('générateur')
        record('Parcours import sans générateur ni ancien résultat réattribué')
        visible_errors=page.locator('.shiny-output-error:not(.shiny-output-error-validation):visible').all_text_contents()
        assert not js_errors,js_errors
        assert not visible_errors,visible_errors
        genuine_responses=[x for x in bad_responses if not x['url'].endswith('/favicon.ico')]
        assert not genuine_responses,genuine_responses
        record('Aucune exception JavaScript ni erreur de sortie Shiny visible',f'404 favicon seulement : {len(bad_responses)-len(genuine_responses)}')
        (OUT/'results.json').write_text(json.dumps({'browser':browser.version,'checks':checks,'js_errors':js_errors,'console_errors':console_errors,'http_errors':bad_responses},ensure_ascii=False,indent=2))
        browser.close()
except Exception as e:
    print('FAIL',type(e).__name__,str(e),flush=True)
    if page:
        try:
            page.screenshot(path=str(OUT/'failure.png'),full_page=True)
            (OUT/'failure.html').write_text(page.content())
            (OUT/'failure.txt').write_text(page.locator('body').inner_text())
        except Exception:pass
    (OUT/'results.json').write_text(json.dumps({'checks':checks,'failure':str(e),'js_errors':js_errors,'console_errors':console_errors,'http_errors':bad_responses},ensure_ascii=False,indent=2))
    raise
finally:
    server.terminate()
    try:server.wait(timeout=8)
    except subprocess.TimeoutExpired:server.kill()
    log.close()
