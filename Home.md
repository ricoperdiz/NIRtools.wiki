Breve tutorial de análises com dados NIR
================
Ricardo de Oliveira Perdiz
2021-02-17 (Atualizado por último: 2021-02-17

# Carrega pacotes

Primeiro, é importante que você tenha instalado os pacotes listados
abaixo para poder executar este tutorial. Executa os comandos abaixo
para instalar os pacotes:

``` r
libs <- c("data.table", "prospectr", "broom","dplyr", "purrr", "tidyr", "ChemoSpec", "caret", "tidymodels", "logger", "MASS", "remotes", "xlsx")
install.packages(libs)
```

``` r
library("NIRtools")
library("caret")
```

    ## Loading required package: lattice

    ## Loading required package: ggplot2

``` r
library("tidymodels")
```

    ## ── Attaching packages ────────────────────────────────────── tidymodels 0.1.2 ──

    ## ✓ broom     0.7.2      ✓ recipes   0.1.15
    ## ✓ dials     0.0.9      ✓ rsample   0.0.8 
    ## ✓ dplyr     1.0.2      ✓ tibble    3.0.6 
    ## ✓ infer     0.5.3      ✓ tidyr     1.1.2 
    ## ✓ modeldata 0.1.0      ✓ tune      0.1.2 
    ## ✓ parsnip   0.1.4      ✓ workflows 0.2.1 
    ## ✓ purrr     0.3.4      ✓ yardstick 0.0.7

    ## ── Conflicts ───────────────────────────────────────── tidymodels_conflicts() ──
    ## x purrr::discard()         masks scales::discard()
    ## x dplyr::filter()          masks stats::filter()
    ## x dplyr::lag()             masks stats::lag()
    ## x purrr::lift()            masks caret::lift()
    ## x yardstick::precision()   masks caret::precision()
    ## x yardstick::recall()      masks caret::recall()
    ## x yardstick::sensitivity() masks caret::sensitivity()
    ## x yardstick::specificity() masks caret::specificity()
    ## x recipes::step()          masks stats::step()

``` r
library("purrr")
library("tidyr")
```

# Lê dados

Vou utilizar o conjunto de dados `nir_data` que acompanha o pacote
`NIRtools` para fazer as análises neste tutorial. Vale ressaltar que
esse conjunto de dados é **extremamente pequeno**, por isso desconsidere
os resultados das análises. Ele servirá apenas de guia para abordar os
procedimentos aqui abordados.

Para eu poder ler o conjunto de dados que acompanha o pacote, eu faço
uso do comando abaixo, `system.file()` para poder descobrir onde está
este arquivo no meu computador. Você pode executá-lo no seu computador e
buscar o arquivo para poder copiá-lo e colocá-lo na sua pasta de
trabalho para facilitar o entendimento dos próximos passos.

``` r
system.file("extdata", "nir_raw.csv", package = "NIRtools")
```

    ## [1] "/Users/ricoperdiz/Library/R/4.0/library/NIRtools/extdata/nir_raw.csv"

Seguindo então com a leitura dos dados, uso o `system.file()` para
providenciar o local do arquivo para utilizá-lo como primeiro argumento
da função `read.table()`, que é a função utilizada para ler o arquivo
`.csv`:

``` r
caminho <- system.file("extdata", "nir_data.csv", package = "NIRtools")
dado1 <- read.table(caminho, sep = "\t", header = TRUE)
head(dado1, 6)[,1:10]
```

    ##   especimenid            SP1    face      coletor number X10001.03  X3999.64
    ## 1       10194 P. aracouchini abaxial Perdiz, R.O.   2856 0.2776265 0.5961316
    ## 2       10194 P. aracouchini adaxial Perdiz, R.O.   2856 0.2542301 0.5672824
    ## 3       10194 P. aracouchini abaxial Perdiz, R.O.   2856 0.2730012 0.5813973
    ## 4       10194 P. aracouchini adaxial Perdiz, R.O.   2856 0.2582242 0.5764732
    ## 5       10194 P. aracouchini abaxial Perdiz, R.O.   2856 0.2776265 0.5961316
    ## 6       10194 P. aracouchini adaxial Perdiz, R.O.   2856 0.2542301 0.5672824
    ##   X4003.497 X4007.354 X4011.211
    ## 1 0.5964082 0.5962480 0.5961008
    ## 2 0.5674334 0.5673867 0.5674006
    ## 3 0.5817484 0.5816703 0.5815431
    ## 4 0.5767084 0.5766730 0.5765890
    ## 5 0.5964082 0.5962480 0.5961008
    ## 6 0.5674334 0.5673867 0.5674006

# Checa dados

Dimensões do objeto `dado1`:

``` r
dim(dado1)
```

    ## [1]   48 1562

Variável identificadora de cada amostra neste objeto se encontra na
variável `especimenid`. Em seus dados, ela pode ser outra variável, pode
ser um nome, pode ser um código etc. No meu caso, são números. Números
iguais demonstram que se trata do mesmo espécime, podendo ser leituras
adicionais de uma mesma face de um folíolo (meus dados são de plantas!),
ou simplesmente leituras de duas faces diferentes do folíolo:

``` r
table(dado1$especimenid)
```

    ## 
    ## 10194 10196 10197 12647 12648 12650 
    ##     8     8     8     8     8     8

A variável identificadora do táxon está presente na coluna `SP1`:

``` r
table(dado1$SP1)
```

    ## 
    ## P. aracouchini   P. calanense 
    ##             24             24
