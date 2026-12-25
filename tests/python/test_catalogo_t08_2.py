"""T08.2: validação estrutural documental, sem prova de direitos ou de validade científica.

O teste consulta fontes independentes do catálogo (T02.1, T06.1, T06.2 e T06.3).
Não executa código R/Stan, não abre datasets e não substitui revisão semântica E2.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CATALOG = ROOT / "scripts/STUDY_CATALOG_T08_2.md"
TAXONOMY = ROOT / "scripts/STUDY_TAXONOMY_T02_1.md"
MANIFEST = ROOT / "reports/t06_1/manifesto_estudos_T06_1.json"
SCIENTIFIC = ROOT / "reports/t06_2/estados_reprodutibilidade_T06_2.json"
MODES = ROOT / "reports/t06_3/modos_operacionais_T06_3.json"
PROVENANCE = ROOT / "data/DATA_PROVENANCE.md"

IDS = re.compile(r"(?m)^### \x60([a-z0-9_-]+)\x60[ \t]*$")
TAX = re.compile(r"(?m)^\| \[\x60([^/]+)\/\x60\]\([^)]*\) \| ([^|]+) \|")
LINK = re.compile(r"(?<!!)\[[^\]]+\]\(([^)\s]+)\)")
FIELDS = ("id", "classe", "pergunta", "objeto", "dados", "metodo",
          "estado", "resultados", "limites", "responsavel",
          "estado_cientifico", "modos_execucao", "proveniencia_direitos",
          "fontes", "corte")
AXES = ("integridade", "sintese", "pipeline", "inferencia", "validacao_cientifica")
OPERATIONS = ("auditoria_rapida", "reexecucao_modelo", "reproducao_desde_dados")
MAIN_SHA = "9c5f026f0fb4d75517c0a7b11d52d34225b804cc"
DATE = "2026-11-23"
PI = "pi-bayesian"
PI_MAIN = "ddde065ea38b424dda28950d702784aa526f3664"
# Evidências próprias de dezembro: README, QA-E10, E07 51850012490,
# E08 51853016339 e T02.6. Não são valores do snapshot de novembro.
PI_AXES = dict(zip(AXES, (
    "N1_INVENTARIO_E_HASH_GIT_AUDITADOS",
    "AUDITORIA_DESCRITIVA_LIMITADA_DOCUMENTADA",
    "REPRODUCAO_INTEGRAL_NAO_CERTIFICADA",
    "EXECUCAO_UNICA_OBSERVADA_NAO_REEXECUTADA",
    "PARECER_DELIMITADO_SEM_HOMOLOGACAO_INDEPENDENTE",
)))
PI_MODES = dict(zip(OPERATIONS, (
    "N2_AUDITORIA_LIMITADA_E08",
    "EXECUCAO_UNICA_E07_SEM_N3_CERTIFICADO",
    "N4_NAO_CERTIFICADO",
)))
PI_COMMANDS = {
    "auditoria_rapida": "`sha256sum reports/pi-bayesian/e07-summary.rds`",
    "reexecucao_modelo": "[workflow E07](../.github/workflows/pi-bayesian-e07-empirical.yml)",
    "reproducao_desde_dados": "PENDENTE_DE_VERIFICACAO",
}



def require(value: bool, detail: str) -> None:
    if not value:
        raise ValueError(detail)


def split_records(raw: str) -> tuple[str, dict[str, str]]:
    matches = list(IDS.finditer(raw))
    require(bool(matches), "nenhuma ficha encontrada")
    records: dict[str, str] = {}
    for i, match in enumerate(matches):
        name = match.group(1)
        require(name not in records, "ID repetido: " + name)
        finish = matches[i + 1].start() if i + 1 < len(matches) else raw.find("\n## Gates abertos", match.end())
        require(finish > match.end(), "fim de ficha ausente: " + name)
        records[name] = raw[match.end():finish]
    return raw[:matches[0].start()], records


def validate(raw: str, taxonomy: str, manifest: dict, scientific: dict,
             modes: dict, *, inspect_paths: bool = True) -> bool:
    preamble, entries = split_records(raw)
    classes = dict((name, kind.strip()) for name, kind in TAX.findall(taxonomy))
    require(len(TAX.findall(taxonomy)) == len(classes) == len(entries) == 34,
            "cobertura atual de 34 IDs")
    require(set(classes) == set(entries), "IDs distintos da taxonomia")
    require(sum(kind == "Laboratório de modelos" for kind in classes.values()) == 12,
            "laboratorios diferentes de 12")
    require(sum(kind == "Estudo aplicado" for kind in classes.values()) == 22,
            "aplicados diferentes de 22")
    by_m = {r["id"]: r for r in manifest["estudos"]}
    by_s = {r["id"]: r for r in scientific["estudos"]}
    by_o = {r["id"]: r for r in modes["estudos"]}
    historical = set(entries) - {PI}
    require(len(historical) == len(by_m) == len(by_s) == len(by_o) == 33
            and historical == set(by_m) == set(by_s) == set(by_o),
            "IDs incoerentes com fontes independentes")
    require(sum(classes[i] == "Estudo aplicado" for i in historical) == 21,
            "aplicados historicos diferentes de 21")
    later = manifest["suplemento_pos_corte"]["estudos"]
    require([r["id"] for r in later] == [PI] and
            classes[PI] == later[0]["classificacao_editorial"] == "Estudo aplicado",
            "registro de dezembro incoerente")
    by_m[PI] = later[0]
    require(scientific["data_corte"] == "2026-11-12", "data do snapshot")
    require(MAIN_SHA in preamble and DATE in preamble, "corte editorial")
    require("issue #14" in preamble and "T06.6" in preamble,
            "gates e evidencias temporais")
    require("não" in preamble.lower(), "fronteira cientifica sem negacao")

    for study_id, section in entries.items():
        require("[\x60" + study_id + "\x60](#" + study_id + ")" in preamble,
                "âncora errada: " + study_id)
        require(re.search(r"(?m)^- \*\*id:\*\* \x60scripts/" + re.escape(study_id) + r"/\x60", section) is not None,
                "caminho historico: " + study_id)
        require(re.search(r"(?m)^- \*\*id:\*\* \x60scripts/" + re.escape(study_id) +
                          r"/\x60 — \[README do estudo\]\(" + re.escape(study_id) +
                          r"/README\.md\)\.", section) is not None,
                "README de identificação errado: " + study_id)
        for field in FIELDS:
            count = len(re.findall(r"(?m)^- \*\*" + field + r":\*\*", section))
            require(count == 1, "campo " + field + " deve ocorrer uma vez: " + study_id)
        require("**classe:** " + classes[study_id] in section,
                "classe incorreta: " + study_id)
        if study_id == PI:
            require("2026-12-25" in section and PI_MAIN in section and
                    "2026-12-22" in section and "sem modificar os snapshots" in section
                    and "NAO_AFERIDO_NESTA_TAREFA" not in section,
                    "fonte/corte dezembro incorreto")
            for marker in ("24/24", "zero conjunções confirmatórias", "480 trajetórias nulas",
                           "D06-02", "onze PENDENTE", "N3/N4 não certificados",
                           "Quarto não renderizado", "51860971218", "51853016339", "51850012490",
                           "publicação externa não autorizada", "nenhum bruto versionado"):
                require(marker.lower() in section.lower(), "ressalva/evidencia pi ausente: " + marker)
            require("## Registro posterior" not in raw and
                    "## Atualização do registro posterior" not in raw,
                    "ficha pi em suplemento")
        else:
            require("2026-11-23" in section and MAIN_SHA in section and
                    "manifesto T06.1 \x602026-11-12\x60" in section and
                    "snapshot T06.2 \x602026-11-12\x60" in section and
                    "contrato T06.3 \x602026-11-12\x60" in section,
                    "fonte/corte não declarado: " + study_id)
        require("PENDENTE_DE_VERIFICACAO" in section,
                "lacunas omitidas: " + study_id)
        require("não" in section.lower(), "falta limitação: " + study_id)
        for axis in AXES:
            match = re.search(r"(?m)^  - \x60" + axis + r"\x60: \x60([A-Z0-9_]+)\x60", section)
            require(match is not None, "eixo ausente: " + study_id + "/" + axis)
            if study_id == PI:
                require(match.group(1) == PI_AXES[axis], "status pi adulterado: " + axis)
            else:
                require(match.group(1) == by_s[study_id]["estados"][axis]["estado"],
                        "status T06.2 adulterado: " + study_id + "/" + axis)
        for mode in OPERATIONS:
            match = re.search(r"(?m)^  - \x60" + mode + r"\x60[^\n]+", section)
            require(match is not None, "modo omitido: " + study_id + "/" + mode)
            line = match.group(0)
            for required in ("**descrição**", "**comando**", "**pré-requisito/gate**",
                             "**condição de acesso**", "**evidência observada",
                             "**restrição**"):
                require(required in line, "dimensao modo: " + study_id + "/" + mode)
            if study_id == PI:
                require("`" + PI_MODES[mode] + "`" in line,
                        "modo pi adulterado: " + mode)
                require(PI_COMMANDS[mode] in line, "comando pi incorreto: " + mode)
                continue
            route = modes.get("rotas_documentadas", {}).get(study_id, {}).get(mode)
            expected_status = route["situacao"] if route else by_o[study_id][mode]
            require("\x60" + expected_status + "\x60" in line,
                    "T06.3 não corresponde: " + study_id + "/" + mode)
            if route and route.get("comando"):
                require("\x60" + route["comando"] + "\x60" in line,
                        "comando nao comprovado: " + study_id + "/" + mode)
            if not route or not route.get("comando"):
                require("PENDENTE_DE_VERIFICACAO" in line,
                        "comando inventado: " + study_id + "/" + mode)
        # Regressões FL: detectar o defeito conhecido, não certificar semântica.
        results = re.search(r"(?m)^- \*\*resultados:\*\* (.+)$", section).group(1)
        require("tipo de saída (console, tabela, gráfico ou arquivo opcional)" not in results
                and "quantidade de arquivos:" not in results,
                "resultado generico FL: " + study_id)
        require(not re.search(r"licen[çc]a[^.;\n]{0,80}\b(?:é|=)\s*\x60?(?:review_required|not_versioned|aggregates_only)\b",
                              section, flags=re.IGNORECASE),
                "confusao textual de direitos FL: " + study_id)
        rights = re.search(r"(?m)^- \*\*proveniencia_direitos:\*\* (.+)$", section).group(1)
        for source in by_m[study_id]["entradas"]:
            license_label = ("license_status=" + source["license_status_fonte"])
            redist_label = ("redistribution_status=" + source["redistribution_status_fonte"])
            require("`" + source["dataset_id"] + "`: `" + license_label + "`, `" +
                    redist_label + "`" in rights,
                    "direitos separados: " + study_id + "/" + source["dataset_id"])
            require("\x60" + source["dataset_id"] + "\x60" in section,
                    "dataset sem identificador: " + study_id)
        require("[DATA_PROVENANCE](../data/DATA_PROVENANCE.md)" in section,
                "ponteiro de direitos: " + study_id)
        if study_id == "caes_raca_f5":
            require(re.search(r"(?m)^- \*\*evidencia_posterior_t06_6:\*\*", section) is not None
                    and "2026-11-16" in section, "piloto F5 não separado")
            require("\x60sintese=NAO_AFERIDO_NESTA_TAREFA\x60" in section,
                    "retroatividade indevida F5")
        else:
            require("**evidencia_posterior_t06_6:**" not in section,
                    "T06.6 extrapolada para " + study_id)
        if inspect_paths:
            require((ROOT / "scripts" / study_id / "README.md").is_file(),
                    "README não existe: " + study_id)

    # Verifica TODOS os destinos Markdown do catálogo, não só nomes.
    for target in LINK.findall(raw):
        from urllib.parse import unquote
        decoded = unquote(target).lower()
        require("data/raw/" not in decoded and "outputs/" not in decoded,
                "link novo para material de dados/resultados: " + target)
        if target.startswith("#"):
            require(target[1:] in entries, "ancora desconhecida: " + target)
            continue
        if target.startswith(("https://", "http://")):
            require(target in {
                "https://github.com/riscotta/bayes-stan-r/issues/14",
                "https://github.com/riscotta/bayes-stan-r/pull/56",
                "https://github.com/riscotta/bayes-stan-r/actions/runs/43881903884",
            }, "link externo nao autorizado: " + target)
            continue
        path = (ROOT / "scripts" / target.split("#")[0]).resolve()
        require(path.is_relative_to(ROOT), "link escapa do repositório")
        if inspect_paths:
            require(path.is_file(), "link relativo quebrado: " + target)
    # Índice principal: uma linha e uma âncora idêntica por ficha; ordem igual.
    index = re.findall(r"(?m)^- \[(?:`)([a-z0-9_-]+)`\]\(#([a-z0-9_-]+)\) — ([^\n]+)$", preamble)
    require(len(index) == 34 and [x[0] for x in index] == list(entries)
            and all(a == b and c == classes[a] for a, b, c in index),
            "indice principal incoerente")
    return True


class TestCatalogoT082(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.content = CATALOG.read_text(encoding="utf-8")
        cls.taxonomy = TAXONOMY.read_text(encoding="utf-8")
        cls.manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
        cls.scientific = json.loads(SCIENTIFIC.read_text(encoding="utf-8"))
        cls.modes = json.loads(MODES.read_text(encoding="utf-8"))

    def test_34_fichas_e_evidencias(self) -> None:
        self.assertTrue(validate(self.content, self.taxonomy, self.manifest,
                                 self.scientific, self.modes))
        self.assertTrue(PROVENANCE.is_file())

    def test_pi_na_ficha_principal_sem_reescrever_snapshot(self) -> None:
        self.assertTrue(validate(self.content, self.taxonomy, self.manifest,
                                 self.scientific, self.modes))
        preamble, entries = split_records(self.content)
        self.assertIn("[`pi-bayesian`](#pi-bayesian)", preamble)
        self.assertIn("34 estudos", preamble)
        self.assertIn("22 aplicados", preamble)
        self.assertIn("12 laboratórios", preamble)
        self.assertIn("[`pi-bayesian/`](pi-bayesian/README.md) | Estudo aplicado", self.taxonomy)
        self.assertNotIn("## Registro posterior", self.taxonomy)
        self.assertEqual(len(self.manifest["estudos"]), 33)
        self.assertNotIn(PI, {r["id"] for r in self.scientific["estudos"]})
        self.assertNotIn(PI, {r["id"] for r in self.modes["estudos"]})
        self.assertIn("scripts/pi-bayesian/", (ROOT / "scripts/README.md").read_text(encoding="utf-8"))
        self.assertTrue((ROOT / "scripts/pi-bayesian/README.md").is_file())
        self.assertIn("onze PENDENTE", entries[PI])
        for path in ("scripts/pi-bayesian/README.md", "scripts/pi-bayesian/ESTADO_ATUAL.md",
                     "reports/pi-bayesian/estados_e00_e10.md"):
            self.assertIn(PI_MAIN, (ROOT / path).read_text(encoding="utf-8"))

    def test_cobertura_diretorios_e_indice_scripts(self) -> None:
        _, entries = split_records(self.content)
        actual = {p.parent.name for p in (ROOT / "scripts").glob("*/README.md")
                  if p.parent.name != "_setup"}
        self.assertEqual(set(entries), actual)
        scripts = (ROOT / "scripts/README.md").read_text(encoding="utf-8")
        self.assertEqual([int(n) for n in re.findall(r"(?m)^### (\d+)\)", scripts)],
                         list(range(1, 35)))
        self.assertIn("### 34) pi-bayesian", scripts)

    def test_rejeita_pi_ausente(self) -> None:
        self.reject_mutation("### `pi-bayesian`", "### `pi-ficticio`",
                             "IDs distintos da taxonomia")

    def test_rejeita_pi_duplicado(self) -> None:
        self.reject_mutation("### `pms_servicos`", "### `pi-bayesian`",
                             "ID repetido")

    def test_rejeita_pi_ancora_omitida(self) -> None:
        self.reject_mutation("- [`pi-bayesian`](#pi-bayesian) — Estudo aplicado",
                             "", "âncora errada: pi-bayesian")

    def test_rejeita_pi_promocao_n3(self) -> None:
        self.reject_mutation("EXECUCAO_UNICA_OBSERVADA_NAO_REEXECUTADA",
                             "INFERENCIA_REEXECUTADA", "status pi adulterado")

    def test_rejeita_pi_promocao_n4(self) -> None:
        self.reject_mutation("N4_NAO_CERTIFICADO", "N4_CERTIFICADO",
                             "modo pi adulterado")

    def test_rejeita_pi_direitos_inventados(self) -> None:
        self.reject_mutation("`pi_bayesian_angio`: `license_status=not_identified`",
                             "`pi_bayesian_angio`: `license_status=homologada`",
                             "direitos separados: pi-bayesian")

    def test_rejeita_pi_ressalva_omitida(self) -> None:
        self.reject_mutation("zero conjunções confirmatórias",
                             "conjunções confirmatórias", "ressalva/evidencia pi ausente")

    def reject_mutation(self, needle: str, replacement: str,
                        expected_error: str) -> None:
        # Precondicao: a fonte intacta deve ser valida antes de testar defeitos.
        self.assertTrue(validate(self.content, self.taxonomy, self.manifest,
                                 self.scientific, self.modes))
        self.assertIn(needle, self.content)
        mutant = self.content.replace(needle, replacement, 1)
        self.assertNotEqual(mutant, self.content)
        # A excecao deve provir do defeito introduzido, nao de outro erro.
        with self.assertRaisesRegex(ValueError, re.escape(expected_error)):
            validate(mutant, self.taxonomy, self.manifest,
                     self.scientific, self.modes, inspect_paths=True)

    def test_linhas_markdown_independentes(self) -> None:
        _, entries = split_records(self.content)
        self.assertEqual(len(entries), 34)
        for study_id, section in entries.items():
            with self.subTest(estudo=study_id):
                lines = section.splitlines()
                for field in FIELDS:
                    self.assertEqual(
                        sum(line.startswith("- **" + field + ":**") for line in lines), 1,
                        "campo em linha propria: " + study_id + "/" + field)
                for mode in OPERATIONS:
                    self.assertEqual(
                        sum(line.startswith("  - \x60" + mode + "\x60") for line in lines), 1,
                        "modo em linha propria: " + study_id + "/" + mode)
                for line in lines:
                    self.assertLessEqual(
                        sum("  - \x60" + mode + "\x60" in line for mode in OPERATIONS), 1,
                        "modos concatenados em " + study_id)
                expected_f5 = int(study_id == "caes_raca_f5")
                self.assertEqual(
                    sum(line.startswith("- **evidencia_posterior_t06_6:**")
                        for line in lines), expected_f5,
                    "T06.6 F5 deve permanecer separada")

    def test_rejeita_id_ausente(self) -> None:
        self.reject_mutation("### \x60caes_raca_f5\x60", "### \x60pseudoestudo_f5\x60",
                             "IDs distintos da taxonomia")

    def test_rejeita_classe_invertida(self) -> None:
        self.reject_mutation("**classe:** Estudo aplicado",
                             "**classe:** Laboratório de modelos",
                             "classe incorreta")

    def test_rejeita_campo_ausente(self) -> None:
        self.reject_mutation("**responsavel:**", "**autor_nao_verificado:**",
                             "campo responsavel deve ocorrer uma vez")

    def test_rejeita_eixo_n2_promovido(self) -> None:
        self.reject_mutation(
            "\x60sintese\x60: \x60NAO_AFERIDO_NESTA_TAREFA\x60",
            "\x60sintese\x60: \x60AUDITORIA_DESCRITIVA_LIMITADA_DOCUMENTADA\x60",
            "status T06.2 adulterado")

    def test_rejeita_inferencia_inventada(self) -> None:
        self.reject_mutation(
            "\x60inferencia\x60: \x60NAO_AFERIDO_NESTA_TAREFA\x60",
            "\x60inferencia\x60: \x60INFERENCIA_REEXECUTADA\x60",
            "status T06.2 adulterado")

    def test_rejeita_modo_omitido(self) -> None:
        self.reject_mutation(
            "\x60reproducao_desde_dados\x60 (reprodução desde dados)",
            "\x60modo_unico\x60 (reprodução desde dados)",
            "modo omitido")

    def test_rejeita_licenca_transformada_em_autorizacao(self) -> None:
        self.reject_mutation("license_status=source_terms_verified",
                             "license_status=redistribuicao_livre_homologada",
                             "direitos separados")

    def test_rejeita_link_dados_protegidos(self) -> None:
        self.reject_mutation(
            "[descrição do manifesto T06.1](../reports/t06_1/README.md)",
            "[descrição do manifesto T06.1](../data/raw/caes_raca_f5/tabelas.csv)",
            "link novo para material de dados/resultados")

    def test_rejeita_retroatividade_f5(self) -> None:
        self.reject_mutation(
            "\x60sintese=NAO_AFERIDO_NESTA_TAREFA\x60",
            "\x60sintese=AUDITORIA_DESCRITIVA_LIMITADA_DOCUMENTADA\x60",
            "retroatividade indevida F5")

    def test_rejeita_fonte_quebrada(self) -> None:
        self.reject_mutation(
            "[descrição do manifesto T06.1](../reports/t06_1/README.md)",
            "[descrição do manifesto T06.1](../reports/t06_1/NAO_EXISTE.md)",
            "link relativo quebrado")

    def test_rejeita_corte_historico_falso(self) -> None:
        self.reject_mutation("manifesto T06.1 \x602026-11-12\x60",
                             "manifesto T06.1 \x602027-11-12\x60",
                             "fonte/corte não declarado")

    def test_rejeita_modo_sem_linha_propria(self) -> None:
        self.reject_mutation("\n  - \x60reexecucao_modelo\x60",
                             "  - \x60reexecucao_modelo\x60",
                             "modo omitido")

    def test_rejeita_direitos_sem_linha_propria(self) -> None:
        self.reject_mutation("\n- **proveniencia_direitos:**",
                             "- **proveniencia_direitos:**",
                             "campo proveniencia_direitos deve ocorrer uma vez")

    def test_rejeita_t06_6_sem_linha_propria(self) -> None:
        self.reject_mutation("\n- **evidencia_posterior_t06_6:**",
                             "- **evidencia_posterior_t06_6:**",
                             "piloto F5 não separado")

    def test_rejeita_resultado_generico_fl(self) -> None:
        self.reject_mutation(
            "Tipo/local declarado: Síntese histórica de comparação M1/M2",
            "Tipo: tipo de saída (console, tabela, gráfico ou arquivo opcional)",
            "resultado generico FL")

    def test_rejeita_confusao_direitos_fl(self) -> None:
        self.reject_mutation(
            "licença do snapshot não identificada",
            "licença do snapshot é review_required",
            "confusao textual de direitos FL")

    def test_rejeita_link_externo_dados(self) -> None:
        self.reject_mutation(
            "[descrição do manifesto T06.1](../reports/t06_1/README.md)",
            "[descrição do manifesto T06.1](https://github.com/riscotta/bayes-stan-r/blob/main/data/raw/x.csv)",
            "link novo para material de dados/resultados")

    def test_rejeita_ancora_desconhecida(self) -> None:
        self.reject_mutation(
            "[`caes_raca_f5`](#caes_raca_f5)",
            "[`caes_raca_f5`](#fantasma) [`caes_raca_f5`](#caes_raca_f5)",
            "ancora desconhecida")

if __name__ == "__main__":
    unittest.main()
