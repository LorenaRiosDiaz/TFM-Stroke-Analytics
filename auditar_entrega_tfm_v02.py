"""Auditoría local de solo lectura del TFM; no entrena ni publica datos."""
from pathlib import Path
import hashlib
import json
import re
import csv
import platform
import argparse
from importlib.metadata import version, PackageNotFoundError

def localizar_raiz():
    parser = argparse.ArgumentParser(description="Auditoría estática del TFM")
    parser.add_argument("--raiz", type=Path, help="Carpeta raíz del proyecto")
    args = parser.parse_args()

    def parece_proyecto(p):
        return all((p / nombre).is_dir() for nombre in
                   ("data", "python", "R", "dashboard", "results"))

    if args.raiz is not None:
        raiz = args.raiz.expanduser().resolve()
        if not parece_proyecto(raiz):
            parser.error("--raiz debe señalar la carpeta que contiene data, python, R, dashboard y results.")
        return raiz

    puntos = (Path(__file__).resolve().parent, Path.cwd().resolve())
    candidatos = list(dict.fromkeys(
        p for punto in puntos for p in (punto, *punto.parents)
        if parece_proyecto(p)
    ))
    if len(candidatos) != 1:
        parser.error("No se encontró una raíz única del TFM. Ejecuta desde TFM_Stroke o indica --raiz. No se ha generado un nuevo informe.")
    return candidatos[0]

ROOT = localizar_raiz()
print("Raíz del proyecto detectada correctamente.")
checks = []

def check(label, ok, detail=''):
    checks.append((label, 'OK' if ok else 'REVISAR', detail))

def md5(path):
    with path.open('rb') as f:
        return hashlib.file_digest(f, 'md5').hexdigest()

def load_json(rel):
    try:
        return json.loads((ROOT / rel).read_text(encoding='utf-8-sig'))
    except (OSError, ValueError):
        return {}

notebooks = ['01_auditoria_datos.ipynb','02_analisis_exploratorio.ipynb',
             '03_particion_datos.ipynb','04_preprocesamiento.ipynb',
             '05_modelos_baseline.ipynb','06_modelos_arboles.ipynb',
             '07_modelos_xgboost.ipynb','08_optimizacion_modelos.ipynb',
             '09_seleccion_calibracion.ipynb','10_evaluacion_final.ipynb',
             '11_interpretabilidad_shap.ipynb']
modules = ['inicio','calidad','exploracion','bioestadistica','regresiones',
           'diagnostico','metodologia','machine_learning']
processed = ['particion_ml.csv','folds_cv_ml.csv'] + [f'configuracion_{s}.json' for s in
    ['ml','cv_ml','baseline_ml','arboles_ml','xgboost_ml','optimizacion_ml','seleccion_ml','final_ml','shap_ml']]
ml_tables = ['comparacion_modelos_iniciales_cv','optimizacion_resumen_cv','final_resumen_test',
             'final_intervalos_test','final_comparacion_oof_test','final_calibracion_curva',
             'shap_importancia_global','shap_importancia_columnas','shap_comprobaciones']
required = ['data/raw/stroke.csv', 'python/preprocesamiento_ml.py','python/modelos_ml.py',
            'R/01_analisis_estadistico.Rmd','dashboard/app.R','dashboard/www/stroke.css',
            'results/objects/R/datos_dashboard.rds','results/objects/R/resultados_dashboard.rds',
            'results/objects/R/modelo_firth_principal.rds',
            'results/objects/ML/modelo_final_ml.joblib',
            'results/reproducibility/R/informacion_dataset.csv',
            'results/reproducibility/R/versiones_paquetes.csv',
            'results/reproducibility/R/sessionInfo.txt']
required += ['python/'+n for n in notebooks] + ['dashboard/modules/'+m+'.R' for m in modules]
required += ['data/processed/'+p for p in processed] + ['results/tables/ML/'+t+'.csv' for t in ml_tables]
for rel in required:
    p=ROOT/rel
    check(rel, p.is_file() and p.stat().st_size>0,
          "Archivo no encontrado" if not p.is_file() else ("Archivo vacío" if p.stat().st_size==0 else "Archivo presente"))

raw=ROOT/'data/raw/stroke.csv'
if raw.is_file():
    check('MD5 dataset original', md5(raw)=='3f25a4c2f2963d969e1a156c08968577')
    try:
        with raw.open(encoding='utf-8-sig',newline='') as f:
            rows=list(csv.DictReader(f))
        ids={r['id']:int(r['stroke']) for r in rows}
        check('Dimensiones y eventos originales', len(rows)==len(ids)==5110 and sum(ids.values())==249)
        with (ROOT/'data/processed/particion_ml.csv').open(encoding='utf-8-sig',newline='') as f:
            parts=list(csv.DictReader(f))
        tr={r['id'] for r in parts if r['Conjunto']=='train'}
        te={r['id'] for r in parts if r['Conjunto']=='test'}
        check('Partición 80/20 sin solapamiento', len(parts)==5110 and len(tr)==4088 and len(te)==1022 and not tr&te and tr|te==set(ids) and sum(ids[i] for i in tr)==199 and sum(ids[i] for i in te)==50)
        with (ROOT/'data/processed/folds_cv_ml.csv').open(encoding='utf-8-sig',newline='') as f:
            folds=list(csv.DictReader(f))
        fids=[r['id'] for r in folds]
        fold_counts=[sum(int(r['fold_cv'])==k for r in folds) for k in range(5)]
        check('Cinco folds exclusivos de entrenamiento', len(fids)==len(set(fids))==4088 and set(fids)==tr and sorted(fold_counts)==[817,817,818,818,818])
    except (OSError,KeyError,ValueError):
        check('Partición y folds', False, 'No se pudieron leer o validar los archivos')

sel=load_json('data/processed/configuracion_seleccion_ml.json')
fin=load_json('data/processed/configuracion_final_ml.json')
for cfg,key,rel in [(sel,'md5_dataset','data/raw/stroke.csv'),(sel,'md5_particion','data/processed/particion_ml.csv'),(sel,'md5_preprocesador','python/preprocesamiento_ml.py'),(sel,'md5_constructor','python/modelos_ml.py'),(fin,'md5_seleccion','data/processed/configuracion_seleccion_ml.json'),(fin,'md5_modelo','results/objects/ML/modelo_final_ml.joblib')]:
    p=ROOT/rel
    check('Integridad: '+rel,p.is_file() and cfg.get(key)==md5(p))
check('Modelo, calibración y umbral congelados', bool(sel and fin) and all(sel.get(k)==fin.get(k) and k in sel for k in ['candidato','estrategia_calibracion','umbral']) and fin.get('umbral')==0.0566552101059054)

# Solo se comunican rutas RELATIVAS y recuentos, nunca las líneas ni los valores.
# Heurística: posibles rutas absolutas locales, no demuestra portabilidad completa.
pattern=re.compile(r'(?i)(?:(?<![\w])[A-Z]:[\\/]|/(?:home|Users)/|OneDrive)')
for folder in ['python','R','dashboard']:
    for p in sorted((ROOT/folder).rglob('*')):
        if not p.is_file() or p.suffix.lower() not in {'.py','.ipynb','.r','.rmd','.css'} or any(x in {'.venv','venv','__pycache__','.ipynb_checkpoints','renv'} for x in p.relative_to(ROOT).parts):
            continue
        try:
            s=p.read_text(encoding='utf-8-sig')
            rel=p.relative_to(ROOT).as_posix()
            if p.suffix=='.ipynb':
                nb=json.loads(s)
                code='\n'.join(''.join(c.get('source',[])) for c in nb['cells'] if c.get('cell_type')=='code')
                rest=json.dumps({'metadata':nb.get('metadata',{}),'outputs':[c.get('outputs',[]) for c in nb['cells']],'markdown':[c.get('source',[]) for c in nb['cells'] if c.get('cell_type')!='code']},ensure_ascii=False)
                check('Rutas en código: '+rel, not pattern.search(code))
                check('Rutas en salidas/metadatos/texto: '+rel, not pattern.search(rest))
            else:
                check('Rutas en texto fuente: '+rel, not pattern.search(s))
        except (OSError,UnicodeError,ValueError,KeyError):
            check('Lectura de '+p.relative_to(ROOT).as_posix(),False)

versions={'python':platform.python_version()}
for pkg in ['numpy','pandas','scikit-learn','scipy','matplotlib','seaborn','xgboost','joblib','ipython','ipykernel','jupyter','nbformat','nbconvert']:
    try: versions[pkg]=version(pkg)
    except PackageNotFoundError: versions[pkg]='NO INSTALADO'
for key,pkg in [('python','python'),('numpy','numpy'),('pandas','pandas'),('sklearn','scikit-learn'),('xgboost','xgboost')]:
    check('Versión del entorno final: '+pkg,fin.get('versiones',{}).get(key)==versions[pkg])
report={'version_auditoria':'0.2', 'raiz_validada':True, 'comprobaciones':[{'elemento':a,'estado':b,'detalle':c} for a,b,c in checks], 'versiones_python':versions,
        'nota':'Auditoría estática; no ejecuta R ni notebooks, no comprueba licencias, no carga objetos serializados y no certifica anonimización.'}
# Única escritura: el informe local, sin datos de pacientes ni rutas absolutas.
(ROOT/'auditoria_entrega_tfm.json').write_text(json.dumps(report,indent=2,ensure_ascii=False),encoding='utf-8')
print('Comprobaciones OK:',sum(b=='OK' for _,b,_ in checks),'/',len(checks))
print('Elementos a revisar:')
for a,b,c in checks:
    if b!='OK': print('-',a,('('+c+')') if c else '')
print('Informe generado: auditoria_entrega_tfm.json')
