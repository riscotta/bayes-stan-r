"""T06.1 — verificação estrutural do manifesto, sem leitura de dados institucionais."""
import copy
import csv
import json
from pathlib import Path
import re
import subprocess
import unittest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "reports/t06_1/manifesto_estudos_T06_1.json"
SHA = re.compile(r"^[0-9a-f]{40}$")
SOURCE_EXT = (".R", ".r", ".py", ".stan", ".Rmd", ".qmd", ".sh", ".ps1")


# Contratos de cobertura confrontados com data/DATA_PROVENANCE.csv e READMEs.
# Revisões do catálogo exigem revisão explícita deste mapa (não é gerado do manifesto sob teste).
EXPECTED_DATASET_LINKS = {
    "caes_raca_f5": [
        "caes_raca_f5"
    ],
    "censo_escolar_tempo_integral": [
        "censo_escolar"
    ],
    "consumer_shopping_trends_beta": [
        "consumer_shopping_trends"
    ],
    "deter_mensal_bioma_uf": [
        "deter_mensal_bioma_uf"
    ],
    "exercises_dataset": [
        "exercises_dataset"
    ],
    "hierarchical": [
        "batting_average"
    ],
    "importacoes_world_bank": [
        "importacoes_world_bank"
    ],
    "isus_sia": [
        "isus_sia"
    ],
    "mega_sena_dezenas": [
        "mega_sena_dezenas"
    ],
    "missing_migrants": [
        "missing_migrants"
    ],
    "mortalidade_sp_0_74": [
        "mortalidade_sp_0_74"
    ],
    "mortality": [
        "mortality"
    ],
    "pms_servicos": [
        "pms_servicos"
    ],
    "pnadc_desocupacao": [
        "pnadc_desocupacao"
    ],
    "pnadc_estudo_i": [
        "pnadc_estudo_i"
    ],
    "prisons_prisoners_unodc": [
        "prisons_prisoners_unodc"
    ],
    "retractions_reason_composition": [
        "retractions_time_to_retraction"
    ],
    "retractions_time_to_retraction": [
        "retractions_time_to_retraction"
    ],
    "retractions_trend": [
        "retractions_time_to_retraction"
    ],
    "rs_seguro": [
        "rs_seguro_macrocrime",
        "rs_seguro_macrocrime_profile",
        "rs_seguro_crime_optional"
    ],
    "saheart": [
        "saheart"
    ],
    "sat_model_selection": [
        "sat"
    ],
    "sherlock_holmes_terms": [
        "sherlock_holmes_terms"
    ],
    "sobrevivencia_cadastral_poa": [
        "sobrevivencia_cadastral_poa"
    ],
    "therapeutic_touch": [
        "therapeutic_touch"
    ]
}
# Registro posterior explícito, não derivado do manifesto sob teste.
EXPECTED_POST_CUT_LINKS = {
    "pi-bayesian": ["pi_bayesian_angio", "pi_bayesian_pilookup", "pi_bayesian_generated"]
}
EXPECTED_POST_CUT_BASE = "9b287e316008e3daf513deaed2bbc6b5874a08db"
EXPECTED_POST_CUT_WORKFLOWS = {
    ".github/workflows/pi-bayesian-e02.yml",
    ".github/workflows/pi-bayesian-e02-stan.yml",
    ".github/workflows/pi-bayesian-e02-resources.yml",
}
EXPECTED_README_SEEDS = {
    "censo_escolar_tempo_integral": 42,
    "consumer_shopping_trends_beta": 20260410,
    "deter_mensal_bioma_uf": 20260316,
    "fruitflies_aft": 42,
    "hierarchical": 123,
    "inhaler_ordinal": 20260302,
    "ipca_sidra_1419": 20260318,
    "pms_servicos": 20260403,
    "pnadc_desocupacao": 20260402,
    "retractions_reason_composition": 20260407,
    "retractions_trend": 20260407,
    "saheart": 123,
    "sat_model_selection": 42,
    "sobrevivencia_cadastral_poa": 20260721
}
EXPECTED_EXTERNAL_GAPS = {
    "coortes_aposentadoria": [
        "Yahoo Finance",
        "BCB/SGS **4390**",
        "BCB/SGS **433**"
    ],
    "fruitflies_aft": [
        "Stat2Data::FruitFlies"
    ],
    "inhaler_ordinal": [
        "pacote **`brms`**"
    ],
    "ipca_sidra_1419": [
        "tabela `1737`",
        "tabela `7060`"
    ],
    "kidney_survival": [
        "pacote **`survival`**"
    ]
}
README_DATASET_ANCHORS = {
    "censo_escolar_tempo_integral": "data/raw/censo_escolar/",
    "retractions_reason_composition": "data/raw/retractions_time_to_retraction/global_scientific_retractions_1927_2026.csv",
    "retractions_trend": "data/raw/retractions_time_to_retraction/global_scientific_retractions_1927_2026.csv",
}
SEED_IN_README = re.compile(r"--seed(?:_model)?\s*=\s*(\d+)|\bseed\s+`(\d+)`", re.IGNORECASE)

def _readme(ident):
    """Somente README público versionado: não lê dados brutos ou fontes institucionais."""
    return (ROOT / "scripts" / ident / "README.md").read_text(encoding="utf-8")


def git_tree():
    output = subprocess.check_output(["git", "ls-tree", "-r", "HEAD"], cwd=ROOT, text=True)
    return {line.split("\t", 1)[1]: line.split()[2] for line in output.splitlines()}


def validate(manifest, tree, provenance):
    if manifest.get("schema_version") != "1.0.0" or manifest.get("tarefa") != "T06.1":
        raise ValueError("schema ou tarefa")
    if not SHA.fullmatch(manifest.get("base_git_commit", "")):
        raise ValueError("SHA-base")
    studies = manifest.get("estudos", [])
    if len(studies) != 33 or len({s["id"] for s in studies}) != 33:
        raise ValueError("cobertura de 33 estudos")
    historical = studies
    supplement = manifest.get("suplemento_pos_corte", {})
    later = supplement.get("estudos", [])
    if (supplement.get("data_registro") != "2026-12-22"
            or supplement.get("base_git_commit") != EXPECTED_POST_CUT_BASE
            or len(later) != len(EXPECTED_POST_CUT_LINKS)
            or {s["id"] for s in later} != set(EXPECTED_POST_CUT_LINKS)
            or {s["id"] for s in historical} & set(EXPECTED_POST_CUT_LINKS)):
        raise ValueError("registro posterior omitido, duplicado ou inconsistente")
    studies = historical + later
    expected = {
        p.split("/")[1] for p in tree
        if re.fullmatch(r"scripts/[^/]+/README\.md", p) and p != "scripts/_setup/README.md"
    }
    if {s["id"] for s in studies} != expected:
        raise ValueError("unidades omitidas ou inventadas")
    for study in studies:
        ident = study["id"]
        if not re.fullmatch(r"[a-z0-9_]+(?:-[a-z0-9_]+)*", ident):
            raise ValueError("id")
        if study["licenca_e_permissoes"]["estado"] != "PENDENTE_DE_HOMOLOGACAO":
            raise ValueError("homologação indevida")
        if study["estado_reproducao"] != "NAO_CERTIFICADO_PELA_T06_1":
            raise ValueError("falso PASS reprodução")
        if study["versao"]["git_commit_de_referencia"] != (EXPECTED_POST_CUT_BASE if ident in EXPECTED_POST_CUT_LINKS else manifest["base_git_commit"]):
            raise ValueError("versão inconsistente")
        if study["seed"]["estado"] == "PENDENTE_DE_VERIFICACAO" and study["seed"]["valor"] is not None:
            raise ValueError("seed não documentada")
        if study["ambiente"]["estado"] != "REFERENCIA_REPOSITORIO_NAO_VALIDADA_POR_ESTUDO":
            raise ValueError("ambiente certificado indevidamente")
        files = study["arquivos"]
        for label in ("codigo", "documentacao", "relatorios_versionados", "outputs_versionados"):
            if label not in files:
                raise ValueError("grupo de arquivos ausente")
            for item in files[label]:
                path = item["caminho"]
                if path not in tree or tree[path] != item["git_blob_sha"] or not SHA.fullmatch(item["git_blob_sha"]):
                    raise ValueError("arquivo/SHA divergente: " + path)
        codes = {x["caminho"] for x in files["codigo"]}
        expected_codes = {p for p in tree if p.startswith(f"scripts/{ident}/") and p.endswith(SOURCE_EXT)}
        if codes != expected_codes:
            raise ValueError("códigos não inventariados: " + ident)
        if {x["caminho"] for x in files["documentacao"]} != {f"scripts/{ident}/README.md"}:
            raise ValueError("README não rastreável")
        for item in study["entradas"]:
            src = provenance.get(item["dataset_id"])
            if src is None or any(item[key] != src[source] for key, source in (
                ("escopo_caminho", "path_scope"),
                ("license_status_fonte", "license_status"),
                ("redistribution_status_fonte", "redistribution_status"),
            )):
                raise ValueError("proveniência não corresponde")
            if item["estado_permissao"] != "PENDENTE_DE_HOMOLOGACAO":
                raise ValueError("licença promovida")
            for file in item["arquivos_git"]:
                if tree.get(file["caminho"]) != file["git_blob_sha"]:
                    raise ValueError("arquivo de entrada divergente")
        for cmd in study["comandos_documentados"]:
            if cmd["execucao_t06_1"] != "NAO_EXECUTADO_NESTA_TAREFA":
                raise ValueError("execução não demonstrada")
            if not cmd["comando"] or cmd["fonte"] not in tree:
                raise ValueError("comando não rastreável")


    # Confronto independente: contrato curado de vínculos, CSV e READMEs públicos.
    actual_links = {s["id"]: [e["dataset_id"] for e in s["entradas"]]
                    for s in studies if s["entradas"]}
    if actual_links != {**EXPECTED_DATASET_LINKS, **EXPECTED_POST_CUT_LINKS}:
        raise ValueError("vínculo obrigatório ausente, duplicado ou atribuído ao estudo errado")
    historical_ids = {dataset for links in EXPECTED_DATASET_LINKS.values() for dataset in links}
    later_ids = {dataset for links in EXPECTED_POST_CUT_LINKS.values() for dataset in links}
    if set(provenance) != historical_ids | later_ids:
        raise ValueError("dataset do catálogo sem cobertura ou dataset não catalogado no contrato")
    if manifest.get("escopo", {}).get("total_registros_proveniencia") != len(historical_ids):
        raise ValueError("contagem de catálogo divergente")
    if manifest["escopo"].get("total_vinculos_catalogo_por_estudo") != sum(
            map(len, EXPECTED_DATASET_LINKS.values())):
        raise ValueError("contagem de vínculos divergente")
    if manifest["escopo"].get("total_seeds_documentadas_em_readmes") != len(EXPECTED_README_SEEDS):
        raise ValueError("contagem de seeds divergente")
    expected_supplement = {
        "total_estudos": len(later),
        "total_registros_proveniencia_novos": len(later_ids - historical_ids),
        "total_vinculos_catalogo_por_estudo": sum(map(len, EXPECTED_POST_CUT_LINKS.values())),
        "total_seeds_documentadas_em_readmes": 0,
        "total_placeholders_de_saida": 0,
        "total_estudos_atual": len(studies),
        "total_registros_proveniencia_atual": len(provenance),
        "total_vinculos_catalogo_atual": sum(map(len, actual_links.values())),
    }
    if supplement.get("escopo") != expected_supplement:
        raise ValueError("contagens do suplemento divergentes")
    n_placeholders = 0
    later_placeholders = 0
    for study in studies:
        ident = study["id"]
        readme = _readme(ident)
        # Uma fonte existente não prova que o comando informado nela existe.
        for cmd in study["comandos_documentados"]:
            source = cmd["fonte"]
            if source == study["documentacao_de_estudo"]:
                source_text = readme
            elif source == ".github/workflows/ci.yml":
                source_text = (ROOT / source).read_text(encoding="utf-8")
            else:
                raise ValueError("fonte do comando fora do escopo documental: " + ident)
            if cmd["comando"] not in source_text:
                raise ValueError("comando literal não encontrado na fonte: " + ident)
        if ident in README_DATASET_ANCHORS and README_DATASET_ANCHORS[ident] not in readme:
            raise ValueError("fonte documental da entrada não encontrada: " + ident)
        documented = {int(a or b) for a, b in SEED_IN_README.findall(readme)}
        expected_seed = EXPECTED_README_SEEDS.get(ident)
        if documented != ({expected_seed} if expected_seed is not None else set()):
            raise ValueError("seed do README diverge do contrato independente: " + ident)
        seed = study["seed"]
        if expected_seed is not None:
            if seed["valor"] != expected_seed or seed["estado"] != "DOCUMENTADA_NO_README_NAO_AFERIDA_EM_EXECUCAO":
                raise ValueError("seed documentada omitida, errada ou com estado falso: " + ident)
            if seed["fonte"] != study["documentacao_de_estudo"]:
                raise ValueError("seed sem proveniência documental: " + ident)
            if "históricas não verificada" not in seed["alcance"]:
                raise ValueError("seed com garantia histórica indevida: " + ident)
        elif seed["valor"] is not None or seed["estado"] != "PENDENTE_DE_VERIFICACAO":
            raise ValueError("seed sem respaldo no README: " + ident)
        gaps = study.get("lacunas_entradas_externas_nao_catalogadas")
        required = EXPECTED_EXTERNAL_GAPS.get(ident, [])
        if not isinstance(gaps, list) or [g["referencia_readme"] for g in gaps] != required:
            raise ValueError("lacuna externa documentada ausente ou inventada: " + ident)
        for gap in gaps:
            if gap["referencia_readme"] not in readme:
                raise ValueError("lacuna não comprovada no README: " + ident)
            if gap["estado"] != "LACUNA_NAO_HOMOLOGADA":
                raise ValueError("licença externa falsamente homologada: " + ident)
            if gap["documentacao_de_estudo"] != study["documentacao_de_estudo"]:
                raise ValueError("fonte de lacuna incorreta: " + ident)
        # O vínculo catalogado prevalece na classificação; lacunas externas
        # permanecem explicitamente rastreadas no campo próprio.
        expected_entry_state = (
            "REFERENCIAS_DOCUMENTADAS_COM_RESTRICOES" if study["entradas"]
            else "FONTE_EXTERNA_DECLARADA_SEM_REGISTRO_DE_PROVENIENCIA" if required
            else "SEM_VINCULO_INVENTARIO_VERIFICADO"
        )
        if study.get("estado_entrada") != expected_entry_state:
            raise ValueError("estado de entrada incoerente: " + ident)
        files = study["arquivos"]
        if any(e["caminho"].endswith("/.gitkeep") for e in files["outputs_versionados"]):
            raise ValueError("placeholder tratado como output científico: " + ident)
        keeps = files.get("placeholders_diretorio_versionados")
        if not isinstance(keeps, list):
            raise ValueError("placeholders não classificados: " + ident)
        if ident in EXPECTED_POST_CUT_LINKS:
            later_placeholders += len(keeps)
            if study["classificacao_editorial"] != "Estudo aplicado":
                raise ValueError("classe posterior incorreta")
            expected_records = {f"scripts/{ident}/{name}.md" for name in
                                ("CONTRATO", "ESTADO_ATUAL", "DIARIO_EVIDENCIAS")}
            records = study.get("registros_vivos", [])
            if set(records) != expected_records or len(records) != len(expected_records) or not expected_records <= set(tree):
                raise ValueError("registros vivos incompletos")
            workflows = study.get("workflows_viabilidade", [])
            if (len(workflows) != len(EXPECTED_POST_CUT_WORKFLOWS)
                    or {entry["caminho"] for entry in workflows} != EXPECTED_POST_CUT_WORKFLOWS
                    or any(tree.get(entry["caminho"]) != entry["git_blob_sha"] for entry in workflows)):
                raise ValueError("workflows de viabilidade omitidos ou SHA divergente")
            integrity = study.get("workflow_integridade", {})
            expected_integrity = ".github/workflows/pi-bayesian-e03.yml"
            if (integrity.get("caminho") != expected_integrity
                    or expected_integrity not in tree
                    or tree[expected_integrity] != integrity.get("git_blob_sha")):
                raise ValueError("workflow de integridade omitido ou SHA divergente")
            analytic = study.get("workflow_base_analitica", {})
            expected_analytic = ".github/workflows/pi-bayesian-e04.yml"
            if (analytic.get("caminho") != expected_analytic
                    or expected_analytic not in tree
                    or tree[expected_analytic] != analytic.get("git_blob_sha")):
                raise ValueError("workflow de base analitica omitido ou SHA divergente")
            exploration = study.get("workflow_exploracao", {})
            expected_exploration = ".github/workflows/pi-bayesian-e05.yml"
            if (exploration.get("caminho") != expected_exploration
                    or expected_exploration not in tree
                    or tree[expected_exploration] != exploration.get("git_blob_sha")):
                raise ValueError("workflow de exploracao omitido ou SHA divergente")
            pilot = study.get("workflow_piloto_sintetico", {})
            expected_pilot = ".github/workflows/pi-bayesian-e06.yml"
            if (pilot.get("caminho") != expected_pilot
                    or expected_pilot not in tree
                    or tree[expected_pilot] != pilot.get("git_blob_sha")):
                raise ValueError("workflow de piloto sintetico omitido ou SHA divergente")
            validation = study.get("workflow_validacao_sintetica", {})
            expected_validation = ".github/workflows/pi-bayesian-e06-validation.yml"
            if (validation.get("caminho") != expected_validation
                    or expected_validation not in tree
                    or tree[expected_validation] != validation.get("git_blob_sha")):
                raise ValueError("workflow de validacao sintetica omitido ou SHA divergente")
            calibration = study.get("workflow_calibracao_independente", {})
            expected_calibration = ".github/workflows/pi-bayesian-e06-calibration.yml"
            if (calibration.get("caminho") != expected_calibration
                    or expected_calibration not in tree
                    or tree[expected_calibration] != calibration.get("git_blob_sha")):
                raise ValueError("workflow de calibracao independente omitido ou SHA divergente")
            qa = study.get("workflow_qa_sintetico", {})
            expected_qa = ".github/workflows/pi-bayesian-e06-qa.yml"
            if (qa.get("caminho") != expected_qa
                    or expected_qa not in tree
                    or tree[expected_qa] != qa.get("git_blob_sha")):
                raise ValueError("workflow de QA sintetico omitido ou SHA divergente")
            qa_complement = study.get("workflow_qa_complementar", {})
            expected_complement = ".github/workflows/pi-bayesian-e06-qa-complement.yml"
            if (qa_complement.get("caminho") != expected_complement
                    or expected_complement not in tree
                    or tree[expected_complement] != qa_complement.get("git_blob_sha")):
                raise ValueError("workflow de QA complementar omitido ou SHA divergente")
            e07 = study.get("workflow_executor_e07", {})
            expected_e07 = ".github/workflows/pi-bayesian-e07-check.yml"
            if (e07.get("caminho") != expected_e07
                    or expected_e07 not in tree
                    or tree[expected_e07] != e07.get("git_blob_sha")):
                raise ValueError("workflow de executor E07 omitido ou SHA divergente")
            empirical = study.get("workflow_empirico_e07", {})
            expected_empirical = ".github/workflows/pi-bayesian-e07-empirical.yml"
            if (empirical.get("caminho") != expected_empirical
                    or expected_empirical not in tree
                    or tree[expected_empirical] != empirical.get("git_blob_sha")):
                raise ValueError("workflow empirico E07 omitido ou SHA divergente")
            e08 = study.get("workflow_diagnostico_e08", {})
            expected_e08 = ".github/workflows/pi-bayesian-e08-summary.yml"
            if (e08.get("caminho") != expected_e08
                    or expected_e08 not in tree
                    or tree[expected_e08] != e08.get("git_blob_sha")):
                raise ValueError("workflow de diagnostico E08 omitido ou SHA divergente")
            if any(p.startswith("data/raw/pi-bayesian/") for p in tree):
                raise ValueError("bruto de pi versionado sem autorização")
            for entry in study["entradas"]:
                source = provenance[entry["dataset_id"]]
                expected_fields = {
                    "fonte_declarada": source["source_name"],
                    "origem_url": source["source_url"],
                    "prioridade_revisao": source["review_priority"],
                    "observacao": source["notes"],
                    "versioned_declarado": False,
                    "arquivos_git": [],
                    "documento": "data/DATA_PROVENANCE.csv",
                }
                if (source["versioned"] != "no" or source["redistribution_status"] != "not_versioned"
                        or source["license_status"] != ("self_generated" if entry["dataset_id"] == "pi_bayesian_generated" else "not_identified")
                        or any(entry.get(k) != v for k, v in expected_fields.items())
                        or entry["dataset_id"] not in readme):
                    raise ValueError("proveniência posterior incoerente")
            if study["comandos_documentados"]:
                raise ValueError("comando empírico posterior não demonstrado")
        else:
            n_placeholders += len(keeps)
        for item in keeps:
            path = item["caminho"]
            if not path.startswith("outputs/" + ident + "/") or not path.endswith("/.gitkeep"):
                raise ValueError("placeholder fora do estudo: " + ident)
            if tree.get(path) != item["git_blob_sha"] or item["bytes"] != 0:
                raise ValueError("placeholder não rastreável: " + path)
        # Cobertura não autorreferente: todos os arquivos versionados nas
        # pastas do estudo devem figurar no manifesto, inclusive placeholders.
        expected_categories = {
            "relatorios_versionados": {
                p for p in tree if p.startswith(f"reports/{ident}/")
            },
            "outputs_versionados": {
                p for p in tree
                if p.startswith(f"outputs/{ident}/") and not p.endswith("/.gitkeep")
            },
            "placeholders_diretorio_versionados": {
                p for p in tree
                if p.startswith(f"outputs/{ident}/") and p.endswith("/.gitkeep")
            },
        }
        for category, expected_paths in expected_categories.items():
            declared_paths = [item["caminho"] for item in files[category]]
            if (len(declared_paths) != len(set(declared_paths))
                    or set(declared_paths) != expected_paths):
                raise ValueError("cobertura de arquivos incompleta: " + ident + "/" + category)
    if n_placeholders != manifest["escopo"].get("total_placeholders_de_saida"):
        raise ValueError("contagem de placeholders divergente")
    if later_placeholders != supplement["escopo"]["total_placeholders_de_saida"]:
        raise ValueError("placeholders do suplemento divergentes")


class ManifestTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.data = json.loads(MANIFEST.read_text(encoding="utf-8"))
        cls.tree = git_tree()
        with (ROOT / "data/DATA_PROVENANCE.csv").open(encoding="utf-8", newline="") as f:
            cls.prov = {x["dataset_id"]: x for x in csv.DictReader(f)}

    def test_33_unidades_e_contratos(self):
        validate(self.data, self.tree, self.prov)

    def test_registro_posterior_sem_omissao_ou_falsa_promocao(self):
        # A base íntegra é precondição dos casos adversariais.
        validate(self.data, self.tree, self.prov)
        for mutate, expected in (
            (lambda d: d["suplemento_pos_corte"]["estudos"].clear(), "registro posterior"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["entradas"].pop(), "vínculo obrigatório"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["licenca_e_permissoes"].update(estado="HOMOLOGADA"), "homologação indevida"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflows_viabilidade"].pop(), "workflows de viabilidade"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_integridade"), "workflow de integridade"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_integridade"].update(git_blob_sha="0" * 40), "workflow de integridade"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_base_analitica"), "workflow de base analitica"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_exploracao"), "workflow de exploracao"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_exploracao"].update(git_blob_sha="0" * 40), "workflow de exploracao"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_piloto_sintetico"), "workflow de piloto sintetico"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_piloto_sintetico"].update(git_blob_sha="0" * 40), "workflow de piloto sintetico"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_validacao_sintetica"), "workflow de validacao sintetica"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_validacao_sintetica"].update(git_blob_sha="0" * 40), "workflow de validacao sintetica"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_calibracao_independente"), "workflow de calibracao independente"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_qa_sintetico"), "workflow de QA sintetico"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_qa_complementar"), "workflow de QA complementar"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_empirico_e07"), "workflow empirico E07"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0].pop("workflow_executor_e07"), "workflow de executor E07"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_executor_e07"].update(git_blob_sha="0" * 40), "workflow de executor E07"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_qa_complementar"].update(git_blob_sha="0" * 40), "workflow de QA complementar"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_qa_sintetico"].update(git_blob_sha="0" * 40), "workflow de QA sintetico"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_calibracao_independente"].update(git_blob_sha="0" * 40), "workflow de calibracao independente"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["workflow_base_analitica"].update(git_blob_sha="0" * 40), "workflow de base analitica"),
            (lambda d: d["suplemento_pos_corte"]["estudos"][0]["registros_vivos"].pop(), "registros vivos"),
            (lambda d: d["suplemento_pos_corte"]["escopo"].update(total_estudos_atual=33), "contagens do suplemento"),
        ):
            bad = copy.deepcopy(self.data)
            mutate(bad)
            with self.subTest(expected=expected), self.assertRaisesRegex(ValueError, expected):
                validate(bad, self.tree, self.prov)
        bad_tree = dict(self.tree, **{"data/raw/pi-bayesian/digits.txt": "0" * 40})
        with self.assertRaisesRegex(ValueError, "bruto de pi versionado"):
            validate(self.data, bad_tree, self.prov)
        bad_prov = dict(self.prov)
        bad_prov["fonte_sem_estudo"] = dict(self.prov["pi_bayesian_angio"])
        with self.assertRaisesRegex(ValueError, "dataset do catálogo sem cobertura"):
            validate(self.data, self.tree, bad_prov)

    def test_sem_falsa_homologacao(self):
        bad = copy.deepcopy(self.data)
        bad["estudos"][0]["licenca_e_permissoes"]["estado"] = "HOMOLOGADA"
        with self.assertRaisesRegex(ValueError, "homologação indevida"):
            validate(bad, self.tree, self.prov)

    def test_hash_adulterado_e_detectado(self):
        bad = copy.deepcopy(self.data)
        bad["estudos"][0]["arquivos"]["codigo"][0]["git_blob_sha"] = "0" * 40
        with self.assertRaisesRegex(ValueError, "arquivo/SHA divergente"):
            validate(bad, self.tree, self.prov)

    def test_seed_e_execucao_nao_inventadas(self):
        bad = copy.deepcopy(self.data)
        s = next(x for x in bad["estudos"] if x["seed"]["estado"] == "PENDENTE_DE_VERIFICACAO")
        s["seed"]["valor"] = 42
        with self.assertRaisesRegex(ValueError, "seed não documentada"):
            validate(bad, self.tree, self.prov)
        bad = copy.deepcopy(self.data)
        bad["estudos"][0]["comandos_documentados"][0]["execucao_t06_1"] = "PASS"
        with self.assertRaisesRegex(ValueError, "execução não demonstrada"):
            validate(bad, self.tree, self.prov)


    def test_vinculos_obrigatorios_incluindo_compartilhamento(self):
        for study_id in ("censo_escolar_tempo_integral", "retractions_reason_composition",
                         "retractions_trend", "rs_seguro"):
            bad = copy.deepcopy(self.data)
            study = next(s for s in bad["estudos"] if s["id"] == study_id)
            study["entradas"].pop()
            with self.subTest(study=study_id), self.assertRaisesRegex(ValueError, "vínculo obrigatório"):
                validate(bad, self.tree, self.prov)

    def test_seeds_documentadas_omitidas_e_incorretas(self):
        for study_id in ("ipca_sidra_1419", "pnadc_desocupacao", "sobrevivencia_cadastral_poa"):
            for value in (None, 987654321):
                bad = copy.deepcopy(self.data)
                seed = next(s for s in bad["estudos"] if s["id"] == study_id)["seed"]
                seed["valor"] = value
                with self.subTest(study=study_id, value=value), self.assertRaisesRegex(ValueError, "seed documentada"):
                    validate(bad, self.tree, self.prov)

    def test_lacunas_remotas_documentadas_sem_licencas_inventadas(self):
        bad = copy.deepcopy(self.data)
        study = next(s for s in bad["estudos"] if s["id"] == "ipca_sidra_1419")
        study["lacunas_entradas_externas_nao_catalogadas"] = []
        with self.assertRaisesRegex(ValueError, "lacuna externa"):
            validate(bad, self.tree, self.prov)
        bad = copy.deepcopy(self.data)
        study = next(s for s in bad["estudos"] if s["id"] == "coortes_aposentadoria")
        study["lacunas_entradas_externas_nao_catalogadas"][0]["estado"] = "LICENCA_HOMOLOGADA"
        with self.assertRaisesRegex(ValueError, "licença externa"):
            validate(bad, self.tree, self.prov)

    def test_placeholders_nao_sao_resultados(self):
        bad = copy.deepcopy(self.data)
        study = next(s for s in bad["estudos"] if s["id"] == "censo_escolar_tempo_integral")
        study["arquivos"]["outputs_versionados"].extend(
            study["arquivos"]["placeholders_diretorio_versionados"][:1])
        with self.assertRaisesRegex(ValueError, "placeholder tratado"):
            validate(bad, self.tree, self.prov)

    def test_cobertura_do_catalogo_nao_e_autorreferente(self):
        bad = copy.deepcopy(self.data)
        study = next(s for s in bad["estudos"] if s["id"] == "retractions_reason_composition")
        study["entradas"][0]["dataset_id"] = "retractions_trend"
        with self.assertRaisesRegex(ValueError, "proveniência não corresponde|vínculo obrigatório"):
            validate(bad, self.tree, self.prov)


    def test_estado_entrada_coerente_com_vinculos_e_lacunas(self):
        for study_id in ("censo_escolar_tempo_integral", "retractions_reason_composition",
                         "retractions_trend"):
            bad = copy.deepcopy(self.data)
            study = next(s for s in bad["estudos"] if s["id"] == study_id)
            study["estado_entrada"] = "SEM_VINCULO_INVENTARIO_VERIFICADO"
            with self.subTest(study=study_id), self.assertRaisesRegex(
                    ValueError, "estado de entrada incoerente"):
                validate(bad, self.tree, self.prov)
        for study_id, state in (
                ("coortes_aposentadoria", "SEM_VINCULO_INVENTARIO_VERIFICADO"),
                ("deck_15wins", "REFERENCIAS_DOCUMENTADAS_COM_RESTRICOES")):
            bad = copy.deepcopy(self.data)
            next(s for s in bad["estudos"] if s["id"] == study_id)["estado_entrada"] = state
            with self.subTest(study=study_id), self.assertRaisesRegex(
                    ValueError, "estado de entrada incoerente"):
                validate(bad, self.tree, self.prov)

    def test_relatorios_omitidos_detectados_pela_arvore_git(self):
        for study_id in ("mortalidade_sp_0_74", "pnadc_estudo_i"):
            bad = copy.deepcopy(self.data)
            study = next(s for s in bad["estudos"] if s["id"] == study_id)
            study["arquivos"]["relatorios_versionados"].pop()
            with self.subTest(study=study_id), self.assertRaisesRegex(
                    ValueError, "cobertura de arquivos incompleta"):
                validate(bad, self.tree, self.prov)

    def test_placeholders_omitidos_com_contagem_adulterada(self):
        for study_id in ("censo_escolar_tempo_integral", "mortalidade_sp_0_74"):
            bad = copy.deepcopy(self.data)
            study = next(s for s in bad["estudos"] if s["id"] == study_id)
            study["arquivos"]["placeholders_diretorio_versionados"].pop()
            bad["escopo"]["total_placeholders_de_saida"] -= 1
            with self.subTest(study=study_id), self.assertRaisesRegex(
                    ValueError, "cobertura de arquivos incompleta"):
                validate(bad, self.tree, self.prov)

    def test_comandos_inventados_rejeitados_por_fonte_literal(self):
        for study_id in ("caes_raca_f5", "mortalidade_sp_0_74"):
            bad = copy.deepcopy(self.data)
            study = next(s for s in bad["estudos"] if s["id"] == study_id)
            study["comandos_documentados"][0]["comando"] = "echo comando_inventado_T06_1"
            with self.subTest(study=study_id), self.assertRaisesRegex(
                    ValueError, "comando literal não encontrado"):
                validate(bad, self.tree, self.prov)


if __name__ == "__main__":
    unittest.main()
