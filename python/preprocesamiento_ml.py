"""Preprocesamiento reutilizable para Stroke Analytics."""
from sklearn.compose import ColumnTransformer
from sklearn.impute import SimpleImputer
from sklearn.pipeline import Pipeline
from sklearn.preprocessing import OneHotEncoder, StandardScaler

NUMERICAS = ["age", "avg_glucose_level", "bmi"]
CATEGORICAS = ["gender", "ever_married", "work_type",
               "Residence_type", "smoking_status"]
BINARIAS = ["hypertension", "heart_disease"]


def crear_preprocesador():
    """Devuelve un transformador nuevo, sin ajustar."""
    numerico = Pipeline([
        ("imputacion", SimpleImputer(strategy="median")),
        ("escalado", StandardScaler()),
    ])
    categorico = OneHotEncoder(handle_unknown="ignore")
    return ColumnTransformer([
        ("num", numerico, NUMERICAS),
        ("cat", categorico, CATEGORICAS),
        ("bin", "passthrough", BINARIAS),
    ], remainder="drop")
