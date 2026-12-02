"""Prepare SAFF OD/station/segment associations using Python's standard library.

No Shiny, GIS or Excel dependency is required. Source files are read-only.
Routes are candidates on the supplied network snapshot, not observed paths.
"""
from __future__ import annotations

import argparse
import collections
import csv
import hashlib
import heapq
import json
import math
from pathlib import Path
import re
import struct
import unicodedata
import xml.etree.ElementTree as ET
import zipfile


def normalized(value):
    value = unicodedata.normalize("NFKD", str(value or ""))
    value = value.encode("ascii", "ignore").decode("ascii").upper()
    return re.sub(r"[^A-Z0-9]+", " ", value).strip()


def stable_id(prefix, values):
    raw = json.dumps(list(values), ensure_ascii=False, separators=(",", ":"))
    return prefix + hashlib.sha256(raw.encode("utf-8")).hexdigest()[:20]


def write_csv(path, rows, fields):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8-sig", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=fields, delimiter=";",
                                extrasaction="ignore")
        writer.writeheader()
        writer.writerows(rows)


def read_csv(path):
    if not path.exists():
        return []
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return list(csv.DictReader(handle, delimiter=";"))


def shp_dbf(archive, base):
    member = next(name for name in archive.namelist()
                  if name.endswith(base + ".dbf"))
    raw = archive.read(member)
    count = struct.unpack_from("<I", raw, 4)[0]
    header, record_length = struct.unpack_from("<HH", raw, 8)
    fields = []
    position = 32
    while raw[position] != 13:
        entry = raw[position:position + 32]
        fields.append((entry[:11].split(b"\0")[0].decode("ascii"),
                       chr(entry[11]), entry[16], entry[17]))
        position += 32
    cpg = member[:-4] + ".cpg"
    encoding = archive.read(cpg).decode("ascii").strip() if cpg in archive.namelist() else "utf-8"
    if encoding.upper() == "UTF-8":
        encoding = "utf-8"
    rows = []
    for index in range(count):
        record = raw[header + index * record_length:header + (index + 1) * record_length]
        if len(record) != record_length or record[0:1] == b"*":
            raise ValueError("Registro DBF excluído/incompleto: associação SHP/DBF precisa de revisão.")
        row, position = {}, 1
        for name, kind, width, decimals in fields:
            value = record[position:position + width].decode(encoding).strip()
            position += width
            if kind in ("N", "F"):
                value = (float(value) if decimals else int(value)) if value and "*" not in value else None
            elif kind == "D":
                value = "" if value in ("", "00000000") else value
            row[name] = value
        rows.append(row)
    return rows


def shp_geometry(archive, base):
    member = next(name for name in archive.namelist()
                  if name.endswith(base + ".shp"))
    raw = archive.read(member)
    if struct.unpack_from(">i", raw, 0)[0] != 9994:
        raise ValueError("Cabeçalho SHP inválido.")
    geometries, position = [], 100
    while position < len(raw):
        length = struct.unpack_from(">i", raw, position + 4)[0] * 2
        record = raw[position + 8:position + 8 + length]
        kind = struct.unpack_from("<i", record, 0)[0]
        if kind == 0:
            geometry = []
        elif kind == 1:
            geometry = [list(struct.unpack_from("<2d", record, 4))]
        elif kind in (3, 5):
            parts, count = struct.unpack_from("<2i", record, 36)
            starts = list(struct.unpack_from("<" + "i" * parts, record, 44)) + [count]
            points = [list(struct.unpack_from("<2d", record, 44 + parts * 4 + index * 16))
                      for index in range(count)]
            geometry = [points[starts[index]:starts[index + 1]] for index in range(parts)]
        else:
            raise ValueError("Tipo de geometria SHP não suportado: " + str(kind))
        geometries.append(geometry)
        position += 8 + length
    return geometries


def read_xlsx(path, sheet_name):
    ns = {"m": "http://schemas.openxmlformats.org/spreadsheetml/2006/main"}
    with zipfile.ZipFile(path) as archive:
        shared = []
        if "xl/sharedStrings.xml" in archive.namelist():
            root = ET.fromstring(archive.read("xl/sharedStrings.xml"))
            shared = ["".join(node.itertext()) for node in root.findall("m:si", ns)]
        wb = ET.fromstring(archive.read("xl/workbook.xml"))
        sheet = next((node for node in wb.findall("m:sheets/m:sheet", ns)
                      if node.get("name") == str(sheet_name)), None)
        if sheet is None:
            raise ValueError("Aba não encontrada: " + str(sheet_name))
        rel_id = sheet.get("{http://schemas.openxmlformats.org/officeDocument/2006/relationships}id")
        rels = ET.fromstring(archive.read("xl/_rels/workbook.xml.rels"))
        target = next(node.get("Target") for node in rels if node.get("Id") == rel_id)
        member = target.lstrip("/") if target.startswith("/") else "xl/" + target
        root = ET.fromstring(archive.read(member))
        rows = []
        for row in root.findall("m:sheetData/m:row", ns):
            values = {}
            for cell in row.findall("m:c", ns):
                letters = re.match(r"[A-Z]+", cell.get("r")).group(0)
                column = 0
                for letter in letters:
                    column = column * 26 + ord(letter) - 64
                kind = cell.get("t")
                node = cell.find("m:v", ns)
                value = node.text if node is not None else None
                if kind == "s" and value is not None:
                    value = shared[int(value)]
                elif kind == "inlineStr":
                    node = cell.find("m:is", ns)
                    value = "".join(node.itertext()) if node is not None else ""
                elif kind not in ("str", "e", "b") and value is not None:
                    value = float(value)
                values[column - 1] = value
            rows.append((int(row.get("r")), values))
        header = rows[0][1]
        records = [(row_number, {header[index]: values.get(index) for index in header})
                   for row_number, values in rows[1:]]
    return records


def distance_km(first, second):
    if not first or not second:
        return float("inf")
    lon1, lat1, lon2, lat2 = map(math.radians, (first[0], first[1], second[0], second[1]))
    value = math.sin((lat2 - lat1) / 2) ** 2 + math.cos(lat1) * math.cos(lat2) * math.sin((lon2 - lon1) / 2) ** 2
    return 6371.0088 * 2 * math.asin(math.sqrt(min(1.0, value)))


def shortest_path(graph, origin, destination):
    if origin == destination:
        return [], 0.0
    queue, distances, parents = [(0.0, origin)], {origin: 0.0}, {}
    while queue:
        cost, current = heapq.heappop(queue)
        if cost > distances[current]:
            continue
        if current == destination:
            path = []
            while current != origin:
                previous, edge_id = parents[current]
                path.append((edge_id, previous, current))
                current = previous
            return list(reversed(path)), cost
        for node, length, edge_id in graph.get(current, []):
            new_cost = cost + length
            if new_cost < distances.get(node, float("inf")):
                distances[node] = new_cost
                parents[node] = (current, edge_id)
                heapq.heappush(queue, (new_cost, node))
    return None, None


def prepare(xlsx_path, shape_path, output_path, year, tolerance_m):
    cad = output_path / "01_cadastros"
    observed = output_path / "06_observados" / "saff"
    processed = observed / "02_processados"
    audit = observed / "03_auditoria"
    for directory in (cad, processed, audit):
        directory.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(shape_path) as archive:
        station_source = shp_dbf(archive, "Estação2026")
        station_points = shp_geometry(archive, "Estação2026")
        line_source = shp_dbf(archive, "LinhaEstação2026")
        line_shapes = shp_geometry(archive, "LinhaEstação2026")
        municipalities = {row["CodigoMuni"]: row for row in shp_dbf(archive, "Municipio2026")}
        states = {row["CodigoUF"]: row["SiglaUF"] for row in shp_dbf(archive, "UF2026")}
        crs_files = [name for name in archive.namelist() if name.lower().endswith(".prj")]
    if len(station_source) != len(station_points) or len(line_source) != len(line_shapes):
        raise ValueError("Quantidade de geometrias difere da quantidade de registros DBF.")
    stations = {}
    for row, points in zip(station_source, station_points):
        municipality = municipalities.get(row["CodigoMuni"], {})
        identifier = str(row["CodigoEsta"])
        if identifier in stations:
            raise ValueError("CodigoEsta duplicado: " + identifier)
        stations[identifier] = {
            "codigo_estacao": identifier, "codigo_ferrovia": row["CodigoFerr"],
            "sigla_estacao": row["CodigoTres"], "estacao": row["NomeEstaca"],
            "municipio": municipality.get("NomeMunici", ""),
            "uf": states.get(municipality.get("CodigoUF"), ""),
            "longitude": points[0][0] if points else None,
            "latitude": points[0][1] if points else None,
            "codigo_situacao": row["CodigoSitu"], "coordenada": points[0] if points else []}
    strict, loose = collections.defaultdict(list), collections.defaultdict(list)
    for row in stations.values():
        strict[tuple(normalized(row[key]) for key in ("uf", "municipio", "estacao"))].append(row)
        loose[tuple(normalized(row[key]) for key in ("uf", "estacao"))].append(row)
    flows = []
    source_records = read_xlsx(xlsx_path, year)
    for number, row in source_records:
        if normalized(row.get("UF Origem")) == "TOTAL":
            continue
        if not any(value is not None for value in row.values()):
            continue
        if not isinstance(row.get("TU"), (int, float)) or not isinstance(row.get("TKU"), (int, float)):
            raise ValueError("TU/TKU não numéricos na linha " + str(number))
        if row["TU"] <= 0 or row["TKU"] < 0:
            raise ValueError("TU/TKU inválidos na linha " + str(number))
        flow = {"ano": year, "linha_planilha": number, "ferrovia": row["Ferrovia"],
                "produto": row["Mercadoria"], "grupo_carga": row["Grupo de Carga"],
                "tu": row["TU"], "tku": row["TKU"], "distancia_saff_km": row["TKU"] / row["TU"]}
        for suffix, label in (("origem", "Origem"), ("destino", "Destino")):
            for field, prefix in (("uf", "UF"), ("estacao", "Estação"), ("municipio", "Município")):
                flow[field + "_" + suffix] = row[prefix + " " + label]
        flow["fluxo_id"] = stable_id("od_", [year, flow["ferrovia"], flow["produto"], flow["grupo_carga"]] +
                                     [flow[field + "_" + suffix] for suffix in ("origem", "destino")
                                      for field in ("uf", "municipio", "estacao")])
        flows.append(flow)
    if len({row["fluxo_id"] for row in flows}) != len(flows):
        raise ValueError("Fluxo OD/produto/ferrovia duplicado na planilha.")
    evidence = collections.defaultdict(collections.Counter)
    for flow in flows:
        for suffix in ("origem", "destino"):
            options = strict[tuple(normalized(flow[field + "_" + suffix]) for field in ("uf", "municipio", "estacao"))]
            if len(options) == 1:
                evidence[flow["ferrovia"]][options[0]["codigo_ferrovia"]] += 1
    associations = {}
    candidates = []
    manual = {row["associacao_id"]: row for row in read_csv(cad / "ajustes_estacoes_saff.csv")}
    for flow in flows:
        for suffix in ("origem", "destino"):
            key = (flow["ferrovia"],) + tuple(flow[field + "_" + suffix] for field in ("uf", "municipio", "estacao"))
            association_id = stable_id("es_", key)
            if association_id not in associations:
                options = strict[tuple(normalized(value) for value in key[1:])]
                method = "Nome, município e UF"
                if not options:
                    options = loose[(normalized(key[1]), normalized(key[3]))]
                    method = "Nome e UF; município original preservado"
                resolved = None
                if association_id in manual and manual[association_id].get("codigo_estacao"):
                    resolved = stations.get(manual[association_id]["codigo_estacao"])
                    if resolved is None:
                        raise ValueError("Código manual de estação inexistente: " + association_id)
                    method = "Associação manual"
                elif len(options) == 1:
                    resolved = options[0]
                elif len(options) > 1:
                    weights = evidence[flow["ferrovia"]]
                    ranking = sorted(options, key=lambda option: weights[option["codigo_ferrovia"]], reverse=True)
                    if weights[ranking[0]["codigo_ferrovia"]] > weights[ranking[1]["codigo_ferrovia"]]:
                        resolved = ranking[0]
                        method += "; código ferroviário predominante nos vínculos únicos"
                record = {"associacao_id": association_id, "ferrovia_planilha": key[0], "uf_planilha": key[1],
                          "municipio_planilha": key[2], "estacao_planilha": key[3],
                          "codigo_estacao": resolved["codigo_estacao"] if resolved else "",
                          "codigo_ferrovia": resolved["codigo_ferrovia"] if resolved else "",
                          "estacao_cadastro": resolved["estacao"] if resolved else "",
                          "municipio_cadastro": resolved["municipio"] if resolved else "",
                          "uf_cadastro": resolved["uf"] if resolved else "",
                          "longitude": resolved["longitude"] if resolved else None,
                          "latitude": resolved["latitude"] if resolved else None,
                          "status": "Associada" if resolved else "Pendente",
                          "metodo": method if resolved else ("Estação não encontrada" if not options else "Mais de um código possível"),
                          "revisar_municipio": bool(resolved and normalized(key[2]) != normalized(resolved["municipio"]))}
                associations[association_id] = record
                for option in options:
                    candidates.append({"associacao_id": association_id, "codigo_estacao": option["codigo_estacao"],
                                       "estacao": option["estacao"], "municipio": option["municipio"], "uf": option["uf"],
                                       "codigo_ferrovia": option["codigo_ferrovia"],
                                       "vinculos_unicos_da_sigla": evidence[key[0]][option["codigo_ferrovia"]]})
            flow["associacao_" + suffix] = association_id
            flow["codigo_" + suffix] = associations[association_id]["codigo_estacao"]
    groups = collections.defaultdict(list)
    for row, shape in zip(line_source, line_shapes):
        groups[(row["CodigoFerr"], row["CodigoLi_1"])].append((row, shape))
    segments, coordinates = [], []
    graph = collections.defaultdict(list)
    strict_graph = collections.defaultdict(list)
    manual_segments = {row["trecho_id"]: row for row in read_csv(cad / "ajustes_trechos_saff.csv")}
    for group_key, rows in groups.items():
        rows.sort(key=lambda item: (item[0]["NumeroSequ"] or 0, item[0]["CodigoLinh"]))
        previous = None
        for row, shape in rows:
            current = stations.get(str(row["CodigoEsta"]))
            identifier = "tr_" + str(row["CodigoLinh"])
            geometry = shape[0] if len(shape) == 1 else []
            extent = row["NumeroExte"]
            delta_km = abs(row["NumeroQuil"] - previous[0]["NumeroQuil"]) if previous else None
            origin = stations.get(str(previous[0]["CodigoEsta"])) if previous else None
            logical = bool(origin and current and extent is not None and extent > 0 and
                           previous and row["NumeroSequ"] is not None and previous[0]["NumeroSequ"] is not None and
                           row["NumeroSequ"] > previous[0]["NumeroSequ"] and
                           origin["codigo_estacao"] != current["codigo_estacao"])
            connection_review = bool(logical and (
                delta_km is None or abs(extent - delta_km) > max(0.01, extent * 0.01) or
                row["NumeroSequ"] != previous[0]["NumeroSequ"] + 1))
            manual_note = ""
            if identifier in manual_segments:
                adjustment = manual_segments[identifier]
                if adjustment.get("codigo_origem"):
                    origin = stations.get(adjustment["codigo_origem"])
                    if origin is None:
                        raise ValueError("Origem manual do trecho inexistente: " + identifier)
                if adjustment.get("codigo_destino"):
                    current = stations.get(adjustment["codigo_destino"])
                    if current is None:
                        raise ValueError("Destino manual do trecho inexistente: " + identifier)
                if adjustment.get("extensao_km"):
                    extent = float(adjustment["extensao_km"].replace(",", "."))
                    if extent <= 0:
                        raise ValueError("Extensão manual deve ser positiva: " + identifier)
                logical = bool(origin and current and extent and extent > 0 and
                               origin["codigo_estacao"] != current["codigo_estacao"])
                if normalized(adjustment.get("usar")) in ("NAO", "FALSE", "0"):
                    logical = False
                connection_review = normalized(adjustment.get("conexao_validada")) not in ("SIM", "TRUE", "1")
                manual_note = adjustment.get("observacao", "")
            mismatch = None
            orientation = 1
            if geometry and origin and current and origin["coordenada"] and current["coordenada"]:
                direct = max(distance_km(geometry[0], origin["coordenada"]), distance_km(geometry[-1], current["coordenada"]))
                reverse = max(distance_km(geometry[-1], origin["coordenada"]), distance_km(geometry[0], current["coordenada"]))
                mismatch = min(direct, reverse) * 1000
                orientation = 1 if direct <= reverse else -1
            drawable = bool(logical and not connection_review and geometry and
                            mismatch is not None and mismatch <= tolerance_m)
            geom_length = sum(distance_km(first, second) for first, second in zip(geometry, geometry[1:])) if geometry else None
            if not logical:
                status = "Sem ligação anterior válida"
            elif connection_review:
                status = "Conexão candidata; sequência/quilometragem precisa de revisão"
            elif not geometry:
                status = "Conexão cadastral sem geometria"
            elif not drawable:
                status = "Conexão cadastral; geometria precisa de revisão"
            else:
                status = "Conexão cadastral e geometria compatíveis"
            segment = {"trecho_id": identifier, "codigo_linha_estacao": row["CodigoLinh"],
                       "codigo_linha": row["CodigoLi_1"], "codigo_ferrovia": row["CodigoFerr"],
                       "codigo_origem": origin["codigo_estacao"] if origin else "",
                       "codigo_destino": current["codigo_estacao"] if current else "",
                       "estacao_origem": origin["estacao"] if origin else "",
                       "estacao_destino": current["estacao"] if current else "",
                       "uf_origem": origin["uf"] if origin else "", "uf_destino": current["uf"] if current else "",
                       "numero_sequencia": row["NumeroSequ"], "extensao_cadastro_km": extent,
                       "extensao_geometria_km": geom_length, "desvio_extremos_m": mismatch,
                       "codigo_bitola": row["CodigoBito"], "codigo_situacao": row["CodigoSitu"],
                       "data_inicio_cadastro": row["DataInicio"], "data_termino_cadastro": row["DataTermin"],
                       "tem_geometria": bool(geometry), "conexao_cadastral": logical,
                       "revisar_conexao": connection_review,
                       "ajuste_manual": identifier in manual_segments, "observacao_manual": manual_note,
                       "desenho_compativel": drawable, "status": status}
            segments.append(segment)
            if logical:
                a, b = segment["codigo_origem"], segment["codigo_destino"]
                graph[a].append((b, extent, identifier))
                graph[b].append((a, extent, identifier))
                if not connection_review:
                    strict_graph[a].append((b, extent, identifier))
                    strict_graph[b].append((a, extent, identifier))
            for part, points in enumerate(shape):
                if orientation == -1 and len(shape) == 1:
                    points = list(reversed(points))
                for order, point in enumerate(points):
                    coordinates.append({"trecho_id": identifier, "parte": part, "ordem": order,
                                        "longitude": point[0], "latitude": point[1]})
            previous = (row, shape)
    segment_lookup = {row["trecho_id"]: row for row in segments}
    if len(segment_lookup) != len(segments):
        raise ValueError("Identificador de linha-estação duplicado.")
    unknown_adjustments = set(manual_segments) - set(segment_lookup)
    if unknown_adjustments:
        raise ValueError("Ajuste manual refere trecho inexistente: " + ",".join(sorted(unknown_adjustments)))
    # No automatic spatial transfer, no fabricated line across a missing connection.
    # Separate station codes remain separate until an explicit interchange is supplied.
    path_cache, path_rows = {}, []
    for flow in flows:
        a, b = flow["codigo_origem"], flow["codigo_destino"]
        key = (a, b)
        if not a or not b:
            path, cost, status = None, None, "Estação pendente"
        elif a == b:
            path, cost, status = [], 0.0, "Mesmo código de estação; percurso interno não identificado"
        else:
            if key not in path_cache:
                path, cost = shortest_path(strict_graph, a, b)
                if path is None:
                    path, cost = shortest_path(graph, a, b)
                path_cache[key] = path, cost
            path, cost = path_cache[key]
            status = "Caminho candidato" if path is not None else "Sem caminho conectado no cadastro"
        flow["status_rota"] = status
        flow["distancia_rota_km"] = cost
        flow["distancia_com_geometria_km"] = None
        flow["cobertura_geometria_pct"] = None
        flow["desvio_distancia_pct"] = None
        flow["revisar_distancia"] = None
        flow["revisar_conexao"] = None
        flow["trechos_conexao_em_revisao"] = ""
        flow["numero_trechos"] = len(path) if path is not None else None
        if path:
            drawable_km = sum(segment_lookup[edge_id]["extensao_cadastro_km"] for edge_id, _, _ in path
                              if segment_lookup[edge_id]["desenho_compativel"])
            flow["distancia_com_geometria_km"] = drawable_km
            flow["cobertura_geometria_pct"] = 100 * drawable_km / cost if cost > 0 else None
            flow["desvio_distancia_pct"] = 100 * (cost / flow["distancia_saff_km"] - 1) if flow["distancia_saff_km"] > 0 else None
            flow["revisar_distancia"] = abs(cost - flow["distancia_saff_km"]) > max(10.0, flow["distancia_saff_km"] * 0.20)
            pending_connections = [edge_id for edge_id, _, _ in path if segment_lookup[edge_id]["revisar_conexao"]]
            flow["revisar_conexao"] = bool(pending_connections)
            flow["trechos_conexao_em_revisao"] = ",".join(pending_connections)
            for order, (edge_id, from_station, to_station) in enumerate(path, 1):
                path_rows.append({"fluxo_id": flow["fluxo_id"], "trecho_id": edge_id, "ordem": order,
                                  "codigo_de": from_station, "codigo_para": to_station,
                                  "tu": flow["tu"], "tku_observado_od": flow["tku"],
                                  "ferrovia_fluxo": flow["ferrovia"], "produto": flow["produto"],
                                  "grupo_carga": flow["grupo_carga"], "revisar_distancia": flow["revisar_distancia"],
                                  "revisar_conexao": flow["revisar_conexao"]})
    loads = collections.defaultdict(lambda: {"tu": 0.0, "numero_fluxos": 0})
    for row in path_rows:
        key = (row["trecho_id"], row["ferrovia_fluxo"], row["grupo_carga"], row["produto"], row["revisar_distancia"], row["revisar_conexao"])
        loads[key]["tu"] += row["tu"]
        loads[key]["numero_fluxos"] += 1
    load_rows = [{"trecho_id": key[0], "ferrovia_fluxo": key[1], "grupo_carga": key[2], "produto": key[3],
                  "revisar_distancia": key[4], **values,
                  "revisar_conexao": key[5],
                  "desenho_compativel": segment_lookup[key[0]]["desenho_compativel"]}
                 for key, values in sorted(loads.items())]
    flow_fields = ["fluxo_id", "ano", "linha_planilha", "ferrovia", "produto", "grupo_carga",
                   "uf_origem", "municipio_origem", "estacao_origem", "uf_destino", "municipio_destino", "estacao_destino",
                   "tu", "tku", "distancia_saff_km", "associacao_origem", "associacao_destino", "codigo_origem", "codigo_destino",
                   "status_rota", "distancia_rota_km", "distancia_com_geometria_km", "cobertura_geometria_pct",
                   "desvio_distancia_pct", "revisar_distancia", "revisar_conexao", "trechos_conexao_em_revisao", "numero_trechos"]
    write_csv(processed / ("fluxos_od_" + str(year) + ".csv"), flows, flow_fields)
    write_csv(cad / "estacoes_saff.csv", list(stations.values()), ["codigo_estacao", "codigo_ferrovia", "sigla_estacao", "estacao", "municipio", "uf", "longitude", "latitude", "codigo_situacao"])
    write_csv(cad / "associacao_estacoes_saff.csv", list(associations.values()), list(next(iter(associations.values()))))
    write_csv(audit / "candidatos_estacoes.csv", candidates, ["associacao_id", "codigo_estacao", "estacao", "municipio", "uf", "codigo_ferrovia", "vinculos_unicos_da_sigla"])
    write_csv(cad / "trechos_saff.csv", segments, list(segments[0]))
    write_csv(processed / "coordenadas_trechos_saff.csv", coordinates, ["trecho_id", "parte", "ordem", "longitude", "latitude"])
    write_csv(processed / ("caminhos_candidatos_" + str(year) + ".csv"), path_rows, ["fluxo_id", "trecho_id", "ordem", "codigo_de", "codigo_para", "tu", "tku_observado_od", "ferrovia_fluxo", "produto", "grupo_carga", "revisar_distancia", "revisar_conexao"])
    write_csv(processed / ("carregamentos_candidatos_" + str(year) + ".csv"), load_rows, ["trecho_id", "ferrovia_fluxo", "grupo_carga", "produto", "revisar_distancia", "revisar_conexao", "tu", "numero_fluxos", "desenho_compativel"])
    if not (cad / "ajustes_estacoes_saff.csv").exists():
        write_csv(cad / "ajustes_estacoes_saff.csv", [], ["associacao_id", "codigo_estacao", "observacao"])
    if not (cad / "ajustes_trechos_saff.csv").exists():
        write_csv(cad / "ajustes_trechos_saff.csv", [], ["trecho_id", "codigo_origem", "codigo_destino", "extensao_km", "usar", "conexao_validada", "observacao"])
    totals = collections.defaultdict(lambda: {"fluxos": 0, "tu": 0.0, "tku": 0.0})
    for flow in flows:
        key = (flow["ferrovia"], flow["status_rota"])
        totals[key]["fluxos"] += 1
        totals[key]["tu"] += flow["tu"]
        totals[key]["tku"] += flow["tku"]
    write_csv(audit / "cobertura_rotas.csv", [{"ferrovia": key[0], "status_rota": key[1], **value} for key, value in sorted(totals.items())], ["ferrovia", "status_rota", "fluxos", "tu", "tku"])
    total_tu = sum(row["tu"] for row in flows)
    total_tku = sum(row["tku"] for row in flows)
    candidate_flows = [row for row in flows if row["status_rota"] == "Caminho candidato"]
    candidate_tu = sum(row["tu"] for row in candidate_flows)
    audited_tu = sum(row["tu"] for row in totals.values())
    if not math.isclose(total_tu, audited_tu, rel_tol=1e-12):
        raise AssertionError("Reconciliação dos volumes OD falhou.")
    summary = {
        "ano_fluxos": year, "fonte_malha": shape_path.name,
        "arquivo_fluxos": xlsx_path.name, "snapshot_malha": "março de 2026",
        "crs_declarado_em_prj": bool(crs_files), "epsg_atribuido": None,
        "tipo_rota": "Caminho candidato pelo menor comprimento cadastral, em rede não direcionada",
        "prioridade_rota": "Usa conexões sem alerta cadastral quando há caminho; amplia para conexões em revisão quando não há",
        "verificacao_disponibilidade_em_2023": "Pendente; datas cadastrais não foram tratadas como inauguração",
        "fluxos": len(flows), "tu_total_od": total_tu, "tku_total_od": total_tku,
        "vinculos_estacao_ferrovia": len(associations),
        "vinculos_associados": sum(row["status"] == "Associada" for row in associations.values()),
        "vinculos_pendentes": sum(row["status"] != "Associada" for row in associations.values()),
        "tu_com_ambas_estacoes": sum(row["tu"] for row in flows if row["codigo_origem"] and row["codigo_destino"]),
        "trechos_registrados": len(segments), "conexoes_cadastrais": sum(row["conexao_cadastral"] for row in segments),
        "trechos_desenho_compativel": sum(row["desenho_compativel"] for row in segments),
        "fluxos_com_caminho_candidato": len(candidate_flows), "tu_com_caminho_candidato": candidate_tu,
        "cobertura_caminhos_tu_pct": 100 * candidate_tu / total_tu if total_tu else 0,
        "fluxos_candidatos_distancia_em_revisao": sum(row["revisar_distancia"] for row in candidate_flows),
        "fluxos_candidatos_conexao_em_revisao": sum(row["revisar_conexao"] for row in candidate_flows),
        "tu_candidatos_sem_revisao_de_conexao_ou_distancia": sum(row["tu"] for row in candidate_flows
                                                                 if not row["revisar_conexao"] and not row["revisar_distancia"]),
        "tolerancia_extremos_m": tolerance_m,
        "observacao_tu": "Total calculado nas linhas OD. TU não deve ser somada entre trechos: a mesma carga atravessa vários trechos.",
        "observacao_tku": "TKU observado permanece no OD; não foi repartido nem copiado como TKU observado por trecho.",
        "observacao_operacao": "Caminhos não verificam direito de passagem, bitola, operação e disponibilidade histórica. Não são carregamentos oficiais do SAFF.",
    }
    (audit / "resumo_preparacao.json").write_text(json.dumps(summary, ensure_ascii=False, indent=2), encoding="utf-8")
    from gerar_conferencia_saff import generate
    generate(output_path, shape_path, year)
    print(json.dumps(summary, ensure_ascii=False, indent=2))


def main():
    parser = argparse.ArgumentParser(description="Preparar associações e caminhos candidatos do SAFF.")
    parser.add_argument("--planilha", required=True, type=Path)
    parser.add_argument("--malha", required=True, type=Path)
    parser.add_argument("--saida", required=True, type=Path)
    parser.add_argument("--ano", type=int, default=2023)
    parser.add_argument("--tolerancia-m", type=float, default=200.0)
    args = parser.parse_args()
    if args.tolerancia_m <= 0 or args.ano < 1900:
        parser.error("Ano/tolerância inválidos.")
    prepare(args.planilha, args.malha, args.saida, args.ano, args.tolerancia_m)


if __name__ == "__main__":
    main()
