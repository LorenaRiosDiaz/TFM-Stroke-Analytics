"""Ejecuta los notebooks en una copia de prueba, sin modificar sus fuentes.
Requiere nbclient y nbformat. No publica archivos ni ejecuta Git.
"""
import argparse
import hashlib
import importlib.metadata as md
import json
import os
from pathlib import Path
import sys
import tempfile
import time
from datetime import datetime

import nbformat
from nbclient import NotebookClient
from jupyter_client.kernelspec import KernelSpecManager

NOMBRES = [
    '01_auditoria_datos.ipynb', '02_analisis_exploratorio.ipynb',
    '03_particion_datos.ipynb', '04_preprocesamiento.ipynb',
    '05_modelos_baseline.ipynb', '06_modelos_arboles.ipynb',
    '07_modelos_xgboost.ipynb', '08_optimizacion_modelos.ipynb',
    '09_seleccion_calibracion.ipynb', '10_evaluacion_final.ipynb',
    '11_interpretabilidad_shap.ipynb',
]
MD5_ESPERADO = '3f25a4c2f2963d969e1a156c08968577'


def ejecutar(ruta, destino, kernel, timeout=3600):
    nb = nbformat.read(ruta, as_version=4)
    celda_actual = [None]
    def progreso(cell, cell_index):
        celda_actual[0] = cell_index + 1
        if cell.cell_type == 'code':
            print(f'  Celda {cell_index + 1}/{len(nb.cells)}', flush=True)
    inicio = time.monotonic()
    error = None
    try:
        NotebookClient(nb, kernel_name=kernel, timeout=timeout,
                       startup_timeout=120, allow_errors=False,
                       force_raise_errors=True,
                       resources={'metadata': {'path': str(ruta.parent)}},
                       on_cell_start=progreso).execute()
    except Exception as exc:
        error = type(exc).__name__
        print(f'ERROR: {error}, celda {celda_actual[0]}. Consulta la copia ejecutada.', flush=True)
    nbformat.write(nb, destino)
    return {'notebook': ruta.name, 'estado': 'ERROR' if error else 'OK',
            'celda_error': celda_actual[0] if error else None,
            'tipo_error': error, 'segundos': round(time.monotonic()-inicio, 2)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--desde', type=int, default=1, choices=range(1,12),
                        help='Reanudar desde un notebook si los anteriores ya terminaron correctamente.')
    args = parser.parse_args()
    raiz = Path(__file__).resolve().parent
    if raiz.name.lower() != 'tfm-stroke-prueba':
        sys.exit('Por seguridad, guarda este script en TFM-Stroke-Prueba, no en el original.')
    entorno = raiz / 'python' / '.venv'
    if Path(sys.prefix).resolve() != entorno.resolve():
        sys.exit('Ejecuta con el Python del entorno virtual de TFM-Stroke-Prueba.')
    datos = raiz / 'data/raw/stroke.csv'
    if not datos.is_file():
        sys.exit('No se encuentra data/raw/stroke.csv.')
    huella = hashlib.md5(datos.read_bytes()).hexdigest()
    if huella != MD5_ESPERADO:
        sys.exit(f'MD5 distinto del original: {huella}. Se cancela la prueba.')
    rutas = [raiz / 'python' / n for n in NOMBRES]
    faltan = [p.name for p in rutas if not p.is_file()]
    if faltan:
        sys.exit('Faltan notebooks: ' + ', '.join(faltan))
    for sub in ('data/processed', 'results/tables', 'results/figures',
                'results/objects', 'results/reproducibility'):
        (raiz / sub).mkdir(parents=True, exist_ok=True)
    destino = raiz / 'results/reproducibility/prueba_python' / datetime.now().strftime('%Y%m%d_%H%M%S_%f')
    destino.mkdir(parents=True)
    informe = {'python': sys.version.split()[0], 'md5_dataset': huella,
               'desde': args.desde, 'versiones': {}, 'notebooks': []}
    for nombre in ('numpy','pandas','scikit-learn','scipy','matplotlib','seaborn','xgboost',
                   'joblib','ipykernel','nbclient','nbformat','jupyter_client'):
        try: informe['versiones'][nombre] = md.version(nombre)
        except md.PackageNotFoundError: informe['versiones'][nombre] = 'NO INSTALADO'
    ruta_informe = destino / 'informe_reproduccion_python.json'
    def guardar():
        ruta_informe.write_text(json.dumps(informe, indent=2, ensure_ascii=False), encoding='utf-8')
    print('MD5 correcto. Python:', informe['python'], flush=True)
    guardar()
    # Kernel temporal con el ejecutable exacto de este proceso; no altera otros kernels.
    anterior = os.environ.get('JUPYTER_PATH')
    try:
        with tempfile.TemporaryDirectory(prefix='tfm_kernel_') as tmp:
            kernel = 'tfm-prueba-local'
            carpeta = Path(tmp) / 'kernels' / kernel
            carpeta.mkdir(parents=True)
            (carpeta/'kernel.json').write_text(json.dumps({
                'argv':[sys.executable,'-m','ipykernel_launcher','-f','{connection_file}'],
                'display_name':'TFM prueba local','language':'python'}), encoding='utf-8')
            os.environ['JUPYTER_PATH'] = tmp + (os.pathsep + anterior if anterior else '')
            spec = KernelSpecManager().get_kernel_spec(kernel)
            if Path(spec.argv[0]).resolve() != Path(sys.executable).resolve():
                sys.exit('El kernel no coincide con el intérprete de prueba.')
            for i, ruta in enumerate(rutas[args.desde-1:], args.desde):
                print(f'\n[{i}/11] {ruta.name}', flush=True)
                registro = ejecutar(ruta, destino / ruta.name, kernel)
                informe['notebooks'].append(registro)
                guardar()
                if registro['estado'] != 'OK':
                    print('Informe:', ruta_informe.relative_to(raiz), flush=True)
                    return 1
                print(f'OK ({registro["segundos"]} s)', flush=True)
    finally:
        if anterior is None: os.environ.pop('JUPYTER_PATH', None)
        else: os.environ['JUPYTER_PATH'] = anterior
    print(f'\nNotebooks completados en esta ejecución: {len(informe["notebooks"])}', flush=True)
    print('Informe:', ruta_informe.relative_to(raiz), flush=True)
    print('Pendiente: comparar las métricas y exportaciones con las originales.', flush=True)
    return 0

if __name__ == '__main__':
    raise SystemExit(main())
