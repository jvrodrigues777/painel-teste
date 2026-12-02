"""Create an offline read-only SAFF review from the prepared CSVs."""
import collections
import json
from pathlib import Path
import zipfile


def generate(output_path, shape_path, year):
    from preparar_saff import read_csv, shp_geometry

    output_path = Path(output_path)
    processed = output_path / "06_observados" / "saff" / "02_processados"
    cad = output_path / "01_cadastros"
    flows = read_csv(processed / ("fluxos_od_" + str(year) + ".csv"))
    numeric = ("tu", "tku", "distancia_saff_km", "distancia_rota_km", "cobertura_geometria_pct")
    for flow in flows:
        for key in numeric:
            flow[key] = float(flow[key]) if flow[key] else None
        for key in ("revisar_conexao", "revisar_distancia"):
            flow[key] = flow[key] == "True"
    stations = read_csv(cad / "estacoes_saff.csv")
    for station in stations:
        for key in ("longitude", "latitude"):
            station[key] = float(station[key]) if station[key] else None
    segments = read_csv(cad / "trechos_saff.csv")
    grouped = collections.defaultdict(list)
    for row in read_csv(processed / "coordenadas_trechos_saff.csv"):
        # SHP multipart parts remain separate in the complete CSV.
        # The overview currently draws only each feature's first part.
        if row["parte"] == "0":
            grouped[row["trecho_id"]].append([float(row["longitude"]), float(row["latitude"])])
    for segment in segments:
        segment["desenho_compativel"] = segment["desenho_compativel"] == "True"
        segment["extensao_cadastro_km"] = float(segment["extensao_cadastro_km"]) if segment["extensao_cadastro_km"] else None
        points = grouped[segment["trecho_id"]]
        stride = max(1, len(points) // 80)
        overview = points[::stride]
        if points and overview[-1] != points[-1]:
            overview.append(points[-1])
        segment["points"] = [[round(x, 5), round(y, 5)] for x, y in overview]
    paths = collections.defaultdict(list)
    for row in read_csv(processed / ("caminhos_candidatos_" + str(year) + ".csv")):
        paths[row["fluxo_id"]].append(row["trecho_id"])
    with zipfile.ZipFile(shape_path) as archive:
        shapes = shp_geometry(archive, "UF2026")
    background = []
    for parts in shapes:
        rings = []
        for points in parts:
            stride = max(1, len(points) // 1500)
            overview = points[::stride]
            if points and overview[-1] != points[-1]:
                overview.append(points[-1])
            rings.append([[round(x, 4), round(y, 4)] for x, y in overview])
        background.append(rings)
    template = Path(__file__).with_name("conferencia_saff_template.html").read_text(encoding="utf-8")
    data = {"flows": flows, "stations": stations, "segments": segments,
            "paths": list(paths.items()), "background": background}
    serialized = json.dumps(data, ensure_ascii=False, separators=(",", ":"), allow_nan=False).replace("<", "\\u003c")
    result = output_path / "06_observados" / "saff" / "CONFERIR_SAFF.html"
    result.write_text(template.replace("__SAFF_DATA__", serialized), encoding="utf-8")
    return result
