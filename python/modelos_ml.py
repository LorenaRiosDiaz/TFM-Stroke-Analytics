"""Construcción reproducible de candidatos para Stroke Analytics."""
from sklearn.pipeline import Pipeline
from sklearn.linear_model import LogisticRegression
from sklearn.tree import DecisionTreeClassifier
from sklearn.ensemble import RandomForestClassifier
from xgboost import XGBClassifier
from preprocesamiento_ml import crear_preprocesador


def crear_modelo(candidato, y_ajuste, semilla=42):
    """Construye un pipeline sin ajustar; los pesos usan solo y_ajuste."""
    familia = candidato['Familia']
    ponderado = candidato['Ponderado']
    parametros = dict(candidato['Parametros'])
    clase = 'balanced' if ponderado else None
    if familia == 'Logística':
        modelo = LogisticRegression(solver='lbfgs', max_iter=2000,
                                    class_weight=clase, random_state=semilla, **parametros)
    elif familia == 'Decision Tree':
        modelo = DecisionTreeClassifier(class_weight=clase, random_state=semilla, **parametros)
    elif familia == 'Random Forest':
        modelo = RandomForestClassifier(class_weight=clase, random_state=semilla,
                                       n_jobs=2, **parametros)
    elif familia == 'XGBoost':
        peso = float((y_ajuste == 0).sum() / (y_ajuste == 1).sum()) if ponderado else 1.0
        modelo = XGBClassifier(objective='binary:logistic', eval_metric='logloss',
                              tree_method='hist', random_state=semilla, n_jobs=2,
                              scale_pos_weight=peso, **parametros)
    else:
        raise ValueError(f'Familia no reconocida: {familia}')
    return Pipeline([('preprocesamiento', crear_preprocesador()), ('modelo', modelo)])
