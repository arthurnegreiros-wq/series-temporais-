# Previsão do número diário de pedidos de uma pizzaria

Código em R da **Atividade Aplicada** da disciplina **Análise de Séries Temporais (EST01077)**, Universidade Estadual da Paraíba (UEPB), 2026.2. Professor: Dr. Suélio Alves de Moura.

Aluno: Arthur Victor Ramos Vidal De Negreiros

## Conteúdo

| Arquivo | Descrição |
|---|---|
| `Trabalho_Series_Temporais.R` | Script completo da análise |
| `base_pizzaria_A.xlsx` | Base de dados já transformada (aba `Dados`: 287 dias, de 13/08/2018 a 26/05/2019) |

## O que o script faz

O script reúne, na ordem das aulas, os scripts disponibilizados na disciplina, com as bases de exemplo trocadas pela série de pedidos diários da *Pizzaria A* (`frequency = 7`, ciclo semanal). As linhas modificadas estão marcadas com `# [ALTERADO]`, e os trechos retirados por repetirem o mesmo gráfico, com `# [REMOVIDO - repetido]`.

1. **Parte 1:** leitura da base, gráfico da série, somas e médias semanais e `monthplot`.
2. **Parte 2:** médias móveis, decomposição, suavização exponencial simples, Holt e Holt-Winters (aditivo e multiplicativo), medidas de erro e teste de Ljung-Box nos resíduos.
3. **Parte 3:** FAC e FACP, teste ADF, diferenciação simples e sazonal, estimação do SARIMA(0,1,1)(0,1,1)₇ com teste de significância dos parâmetros, diagnóstico dos resíduos e previsão.

## Como executar

1. Baixe os dois arquivos para uma mesma pasta.
2. No R, defina essa pasta como diretório de trabalho (linha `setwd` no início do script).
3. Instale os pacotes, se necessário:

```r
install.packages(c("readxl", "forecast", "fpp2", "urca", "TSA", "lmtest", "FinTS"))
```

4. Execute o script do início ao fim.

## Sobre os dados

Os dados vêm de uma pizzaria real, cujo uso acadêmico foi autorizado mediante acordo de sigilo. Por isso, o número de pedidos foi multiplicado por uma constante positiva não divulgada, as datas foram deslocadas por um número fixo de semanas e foram removidas todas as informações que identificam o estabelecimento. Essas transformações não alteram a estrutura de autocorrelação, a tendência nem a sazonalidade da série.
