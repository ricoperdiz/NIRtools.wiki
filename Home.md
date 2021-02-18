Breve tutorial de análises com dados NIR
================
Ricardo de Oliveira Perdiz
2021-02-17 (Atualizado por último: 2021-02-17

# Carregamento de pacotes, leitura e checagem de dados

## Carrega pacotes

Primeiro, é importante que você tenha instalado os pacotes listados
abaixo para poder executar este tutorial. Executa os comandos abaixo
para instalar os pacotes:

``` r
libs <- c("data.table", "dplyr", "purrr", "tidyr", "caret", "tidymodels", "pls")
install.packages(libs)
```

Após instalar todos os pacotes acima, carregue-os executando os comandos
abaixo:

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
library("MASS")
```

    ## 
    ## Attaching package: 'MASS'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     select

``` r
library("pls")
```

    ## 
    ## Attaching package: 'pls'

    ## The following object is masked from 'package:caret':
    ## 
    ##     R2

    ## The following object is masked from 'package:stats':
    ## 
    ##     loadings

## Lê dados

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

## Checa dados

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

# Separação do conjunto de dados em conjunto `treino` e `teste`

Vamos utilizar aqui as funcionalidades do pacote `tidymodels`. Vou
estabelecer uma `seed` para que vocês cheguem ao mesmo resultado, caso
utilizem estas “receitas” durante o aprendizado do tutorial.

``` r
set.seed(221015)
```

Para separar os dados em conjunto treino e teste, utilizamos três
funções:

-   `initial_split()` do pacote `rsample`, que é carregado
    automaticamente ao se chamar o pacote `tidymodels` - esta função
    cria índices para separar o conjunto de dados em `treino` e `teste`.
    Por padrão, a função divide o conjunto de dados em 75% para `treino`
    e 25% para `teste`. Caso você queira outra proporção, altere o
    argumento `prop`. Em caso de dúvida, veja o `?` desta função
    executando o comando `?initial_split`.

``` r
dado1_split <- initial_split(dado1, strata = "SP1")
```

-   funções `training()` e `testing()`, ambas do mesmo pacote
    `rsample()` - ambas recebem o objeto criado com a função
    `initial_split()`, `dado1_split`, e dividem o treino em conjuntos
    `treino` e `teste`, respectivamente:

``` r
treino <- training(dado1_split)
table(treino$SP1)
```

    ## 
    ## P. aracouchini   P. calanense 
    ##             18             18

``` r
teste <- testing(dado1_split)
table(teste$SP1)
```

    ## 
    ## P. aracouchini   P. calanense 
    ##              6              6

# Criando receitas de dados

Vou utilizar abaixo o ambiente de pré-processamento do pacote
[recipes](https://recipes.tidymodels.org/index.html). Ele facilita a
criação de “receitas” que permitem a criação e documentação de conjuntos
de dados para serem utilizados posteriormente em análises do
`tidymodels`, permitindo ao usuário um fluxo contínuo de análise de
dados e a facilidade na reutilização do mesmo conjunto de dados para
diversas análises. Recomendo o aprendizado destas novas (algumas não tão
novas, como é o caso do pacote `caret`) ferramentas de pré-processamento
e análise de dados em R.

Separei o tópico de análises em `Sem receitas` e `Com receitas`. Caso
você prossiga nesta seção, você poderá utilizar os objetos aqui
construídos na seção `Com receitas` de todas as análises.

A primeira função desta abordagem é a função `recipe()`, em que usamos
uma fórmula `SP1 ~ .` para dizer que `SP1` é nossa variável resposta e
as demais são as variáveis preditoras, representadas pelo `.` na
fórmula. Porém, sabemos que nosso conjunto de dados `dado1` possui
outras variáveis que não são preditoras, como `face` e `coletor`.

Aí entra o papel da função `update_role()` em que informamos o papel de
cada variável extra em nosso conjunto de dados. Por exemplo, as
variáveis `coletor`e `number` são identificadores da coleta. Então,
iniciamos a função com o objeto contendo a receita, `dado1_receita`, e
colocamos estas duas variáveis, sem aspas, em seguida, seguido do
argumento `new_role`, em que colocamos um texto informando que papel é
esse. Ao utilziarmos esta receita nos passos de análises, essas
variáveis não serão analisadas pois terão a informação desses `papéis`
que elas têm no conjunto de dados.

``` r
update_role(dado1_receita, coletor, number, new_role = "dados do espécime")
```

``` r
# receita para analise
dado1_receita <- recipes::recipe(SP1 ~ ., data = treino)
dado1_receita <- update_role(dado1_receita, especimenid, new_role = "id")
dado1_receita <- update_role(dado1_receita, coletor, number, new_role = "dados do espécime")
dado1_receita <- update_role(dado1_receita, face, new_role = "identificador da face do foliolo")
dado1_receita <- prep(dado1_receita)
dado1_receita
```

    ## Data Recipe
    ## 
    ## Inputs:
    ## 
    ##                              role #variables
    ##                 dados do espécime          2
    ##                                id          1
    ##  identificador da face do foliolo          1
    ##                           outcome          1
    ##                         predictor       1557
    ## 
    ## Training data contained 36 data points and no missing data.

Vejam que os comandos acima ficaram muito repetitivos, pois a receita
`dado1_receita` aparece múltiplas vezes. Caso utilizássemos o
encadeamento de ações proporcionado pelo operador `%>%`, o texto ficaria
mais limpo. Porém, devo admitir que isto é uma questão de preferência.
Aos interessados, sugiro ler o texto [Base R
vs. Tidyverse](https://labotam.github.io/base-tidyverse.html#o-operador-e-o-encadeamento-de-a%C3%A7%C3%B5es)
de nosso [Curso básico de Introdução ao R](https://labotam.github.io/)
para aprender um pouquinho mais sobre este operador, presente no pacote
`magrittr`.

``` r
dado1_receita <- 
  recipes::recipe(SP1 ~ ., data = treino) %>% 
  update_role(., especimenid, new_role = "id") %>% 
  update_role(dado1_receita, coletor, number, new_role = "dados do espécime") %>% 
  update_role(dado1_receita, face, new_role = "identificador da face do foliolo") %>% 
  prep()
```

### Conjuntos `treino` e `teste` pós-receita

``` r
teste_processado <- bake(dado1_receita, new_data = teste)
teste_processado
```

    ## # A tibble: 12 x 1,562
    ##    especimenid face  coletor number X10001.03 X3999.64 X4003.497 X4007.354
    ##          <int> <fct> <fct>    <int>     <dbl>    <dbl>     <dbl>     <dbl>
    ##  1       10194 abax… Perdiz…   2856     0.273    0.581     0.582     0.582
    ##  2       10194 adax… Perdiz…   2856     0.258    0.576     0.577     0.577
    ##  3       10196 adax… Perdiz…   2858     0.267    0.712     0.712     0.711
    ##  4       10196 abax… Perdiz…   2858     0.276    0.703     0.703     0.703
    ##  5       10196 adax… Perdiz…   2858     0.267    0.712     0.712     0.711
    ##  6       10197 abax… Perdiz…   2859     0.276    0.668     0.668     0.668
    ##  7       12647 adax… Perdiz…   3236     0.329    0.714     0.715     0.715
    ##  8       12647 adax… Perdiz…   3236     0.320    0.735     0.736     0.736
    ##  9       12648 abax… Perdiz…   3237     0.418    0.748     0.749     0.749
    ## 10       12648 abax… Perdiz…   3237     0.402    0.745     0.746     0.745
    ## 11       12650 adax… Perdiz…   3239     0.342    0.744     0.744     0.744
    ## 12       12650 abax… Perdiz…   3239     0.342    0.713     0.714     0.714
    ## # … with 1,554 more variables: X4011.211 <dbl>, X4015.068 <dbl>,
    ## #   X4018.925 <dbl>, X4022.781 <dbl>, X4026.638 <dbl>, X4030.495 <dbl>,
    ## #   X4034.352 <dbl>, X4038.209 <dbl>, X4042.066 <dbl>, X4045.923 <dbl>,
    ## #   X4049.78 <dbl>, X4053.637 <dbl>, X4057.494 <dbl>, X4061.351 <dbl>,
    ## #   X4065.208 <dbl>, X4069.065 <dbl>, X4072.922 <dbl>, X4076.779 <dbl>,
    ## #   X4080.635 <dbl>, X4084.492 <dbl>, X4088.349 <dbl>, X4092.206 <dbl>,
    ## #   X4096.063 <dbl>, X4099.92 <dbl>, X4103.777 <dbl>, X4107.634 <dbl>,
    ## #   X4111.491 <dbl>, X4115.348 <dbl>, X4119.205 <dbl>, X4123.062 <dbl>,
    ## #   X4126.918 <dbl>, X4130.775 <dbl>, X4134.632 <dbl>, X4138.489 <dbl>,
    ## #   X4142.346 <dbl>, X4146.203 <dbl>, X4150.06 <dbl>, X4153.917 <dbl>,
    ## #   X4157.774 <dbl>, X4161.631 <dbl>, X4165.488 <dbl>, X4169.345 <dbl>,
    ## #   X4173.202 <dbl>, X4177.059 <dbl>, X4180.916 <dbl>, X4184.772 <dbl>,
    ## #   X4188.629 <dbl>, X4192.486 <dbl>, X4196.343 <dbl>, X4200.2 <dbl>,
    ## #   X4204.057 <dbl>, X4207.914 <dbl>, X4211.771 <dbl>, X4215.628 <dbl>,
    ## #   X4219.485 <dbl>, X4223.342 <dbl>, X4227.199 <dbl>, X4231.056 <dbl>,
    ## #   X4234.913 <dbl>, X4238.77 <dbl>, X4242.626 <dbl>, X4246.483 <dbl>,
    ## #   X4250.34 <dbl>, X4254.197 <dbl>, X4258.054 <dbl>, X4261.911 <dbl>,
    ## #   X4265.768 <dbl>, X4269.625 <dbl>, X4273.482 <dbl>, X4277.339 <dbl>,
    ## #   X4281.196 <dbl>, X4285.053 <dbl>, X4288.91 <dbl>, X4292.767 <dbl>,
    ## #   X4296.624 <dbl>, X4300.48 <dbl>, X4304.337 <dbl>, X4308.194 <dbl>,
    ## #   X4312.051 <dbl>, X4315.908 <dbl>, X4319.765 <dbl>, X4323.622 <dbl>,
    ## #   X4327.479 <dbl>, X4331.336 <dbl>, X4335.193 <dbl>, X4339.05 <dbl>,
    ## #   X4342.907 <dbl>, X4346.764 <dbl>, X4350.621 <dbl>, X4354.478 <dbl>,
    ## #   X4358.334 <dbl>, X4362.191 <dbl>, X4366.048 <dbl>, X4369.905 <dbl>,
    ## #   X4373.762 <dbl>, X4377.619 <dbl>, X4381.476 <dbl>, X4385.333 <dbl>,
    ## #   X4389.19 <dbl>, X4393.047 <dbl>, …

``` r
juice(dado1_receita)
```

    ## # A tibble: 36 x 1,562
    ##    especimenid face  coletor number X10001.03 X3999.64 X4003.497 X4007.354
    ##          <int> <fct> <fct>    <int>     <dbl>    <dbl>     <dbl>     <dbl>
    ##  1       10194 abax… Perdiz…   2856     0.278    0.596     0.596     0.596
    ##  2       10194 adax… Perdiz…   2856     0.254    0.567     0.567     0.567
    ##  3       10194 adax… Perdiz…   2856     0.258    0.576     0.577     0.577
    ##  4       10194 abax… Perdiz…   2856     0.278    0.596     0.596     0.596
    ##  5       10194 adax… Perdiz…   2856     0.254    0.567     0.567     0.567
    ##  6       10194 abax… Perdiz…   2856     0.273    0.581     0.582     0.582
    ##  7       10196 abax… Perdiz…   2858     0.274    0.681     0.681     0.681
    ##  8       10196 adax… Perdiz…   2858     0.278    0.673     0.672     0.672
    ##  9       10196 abax… Perdiz…   2858     0.276    0.703     0.703     0.703
    ## 10       10196 abax… Perdiz…   2858     0.274    0.681     0.681     0.681
    ## # … with 26 more rows, and 1,554 more variables: X4011.211 <dbl>,
    ## #   X4015.068 <dbl>, X4018.925 <dbl>, X4022.781 <dbl>, X4026.638 <dbl>,
    ## #   X4030.495 <dbl>, X4034.352 <dbl>, X4038.209 <dbl>, X4042.066 <dbl>,
    ## #   X4045.923 <dbl>, X4049.78 <dbl>, X4053.637 <dbl>, X4057.494 <dbl>,
    ## #   X4061.351 <dbl>, X4065.208 <dbl>, X4069.065 <dbl>, X4072.922 <dbl>,
    ## #   X4076.779 <dbl>, X4080.635 <dbl>, X4084.492 <dbl>, X4088.349 <dbl>,
    ## #   X4092.206 <dbl>, X4096.063 <dbl>, X4099.92 <dbl>, X4103.777 <dbl>,
    ## #   X4107.634 <dbl>, X4111.491 <dbl>, X4115.348 <dbl>, X4119.205 <dbl>,
    ## #   X4123.062 <dbl>, X4126.918 <dbl>, X4130.775 <dbl>, X4134.632 <dbl>,
    ## #   X4138.489 <dbl>, X4142.346 <dbl>, X4146.203 <dbl>, X4150.06 <dbl>,
    ## #   X4153.917 <dbl>, X4157.774 <dbl>, X4161.631 <dbl>, X4165.488 <dbl>,
    ## #   X4169.345 <dbl>, X4173.202 <dbl>, X4177.059 <dbl>, X4180.916 <dbl>,
    ## #   X4184.772 <dbl>, X4188.629 <dbl>, X4192.486 <dbl>, X4196.343 <dbl>,
    ## #   X4200.2 <dbl>, X4204.057 <dbl>, X4207.914 <dbl>, X4211.771 <dbl>,
    ## #   X4215.628 <dbl>, X4219.485 <dbl>, X4223.342 <dbl>, X4227.199 <dbl>,
    ## #   X4231.056 <dbl>, X4234.913 <dbl>, X4238.77 <dbl>, X4242.626 <dbl>,
    ## #   X4246.483 <dbl>, X4250.34 <dbl>, X4254.197 <dbl>, X4258.054 <dbl>,
    ## #   X4261.911 <dbl>, X4265.768 <dbl>, X4269.625 <dbl>, X4273.482 <dbl>,
    ## #   X4277.339 <dbl>, X4281.196 <dbl>, X4285.053 <dbl>, X4288.91 <dbl>,
    ## #   X4292.767 <dbl>, X4296.624 <dbl>, X4300.48 <dbl>, X4304.337 <dbl>,
    ## #   X4308.194 <dbl>, X4312.051 <dbl>, X4315.908 <dbl>, X4319.765 <dbl>,
    ## #   X4323.622 <dbl>, X4327.479 <dbl>, X4331.336 <dbl>, X4335.193 <dbl>,
    ## #   X4339.05 <dbl>, X4342.907 <dbl>, X4346.764 <dbl>, X4350.621 <dbl>,
    ## #   X4354.478 <dbl>, X4358.334 <dbl>, X4362.191 <dbl>, X4366.048 <dbl>,
    ## #   X4369.905 <dbl>, X4373.762 <dbl>, X4377.619 <dbl>, X4381.476 <dbl>,
    ## #   X4385.333 <dbl>, X4389.19 <dbl>, X4393.047 <dbl>, …

# Análises

## Derivadas

Em construção.

## Análise discriminante linear (LDA)

### Sem receitas

Em construção.

### Com receitas

#### Usando `caret`

##### Validação cruzada *Leave-one-out* - LOOCV

``` r
ldactrl <- 
  trainControl(
    method = "LOOCV",
    verboseIter = TRUE,
    savePredictions = "final")
```

``` r
lda_loocv <-
  train(
    dado1_receita, treino,
    method = "lda",
    trControl = ldactrl,
    verbose = TRUE
  )
```

``` r
# Check CV profile
print(lda_loocv)
```

    ## Linear Discriminant Analysis 
    ## 
    ##   36 samples
    ## 1561 predictors
    ##    2 classes: 'P. aracouchini', 'P. calanense' 
    ## 
    ## Recipe steps:  
    ## Resampling: Leave-One-Out Cross-Validation 
    ## Summary of sample sizes: 35, 35, 35, 35, 35, 35, ... 
    ## Resampling results:
    ## 
    ##   Accuracy  Kappa
    ##   1         1

###### Predição de amostras do conjunto teste

``` r
# vamos predizer as amostras
lda_preditos <-
  predict(lda_loocv, newdata = teste_processado)
confusionMatrix(data = lda_preditos, reference = teste_processado$SP1)
```

    ## Confusion Matrix and Statistics
    ## 
    ##                 Reference
    ## Prediction       P. aracouchini P. calanense
    ##   P. aracouchini              6            0
    ##   P. calanense                0            6
    ##                                         
    ##                Accuracy : 1             
    ##                  95% CI : (0.7354, 1)   
    ##     No Information Rate : 0.5           
    ##     P-Value [Acc > NIR] : 0.0002441     
    ##                                         
    ##                   Kappa : 1             
    ##                                         
    ##  Mcnemar's Test P-Value : NA            
    ##                                         
    ##             Sensitivity : 1.0           
    ##             Specificity : 1.0           
    ##          Pos Pred Value : 1.0           
    ##          Neg Pred Value : 1.0           
    ##              Prevalence : 0.5           
    ##          Detection Rate : 0.5           
    ##    Detection Prevalence : 0.5           
    ##       Balanced Accuracy : 1.0           
    ##                                         
    ##        'Positive' Class : P. aracouchini
    ## 

## Regressão parcial de mínimos quadrados (PLS)

### Sem receitas

Em construção.

### Com receitas

#### Usando `caret`

Vamos usar a função `trainControl()` para estocar os parâmetros de nossa
análise. Em seguida, utilizaremos a função `train()` para treinar nosso
conjunto de dados `treino`.

##### Validação cruzada simples

``` r
ctrl <-
  trainControl(
    method = "cv",
    savePredictions = "final")
```

``` r
plsfitcv <-
  train(
    dado1_receita, treino,
    method = "pls",
    metric = "Accuracy",
    trControl = ctrl,
    tuneLength = 10,
    verbose = TRUE
  )
```

``` r
# Check CV profile
print(plsfitcv)
```

    ## Partial Least Squares 
    ## 
    ##   36 samples
    ## 1561 predictors
    ##    2 classes: 'P. aracouchini', 'P. calanense' 
    ## 
    ## Recipe steps:  
    ## Resampling: Cross-Validated (10 fold) 
    ## Summary of sample sizes: 32, 33, 33, 32, 32, 32, ... 
    ## Resampling results across tuning parameters:
    ## 
    ##   ncomp  Accuracy  Kappa
    ##    1     1         1    
    ##    2     1         1    
    ##    3     1         1    
    ##    4     1         1    
    ##    5     1         1    
    ##    6     1         1    
    ##    7     1         1    
    ##    8     1         1    
    ##    9     1         1    
    ##   10     1         1    
    ## 
    ## Accuracy was used to select the optimal model using the largest value.
    ## The final value used for the model was ncomp = 1.

``` r
plot(plsfitcv)
```

![](home_files/figure-gfm/unnamed-chunk-28-1.png)<!-- -->

###### Predição de amostras do conjunto teste

``` r
# vamos predizer as amostras
preditos <- predict(plsfitcv, newdata = teste_processado)
confusionMatrix(data = preditos, reference = teste_processado$SP1)
```

    ## Confusion Matrix and Statistics
    ## 
    ##                 Reference
    ## Prediction       P. aracouchini P. calanense
    ##   P. aracouchini              6            0
    ##   P. calanense                0            6
    ##                                         
    ##                Accuracy : 1             
    ##                  95% CI : (0.7354, 1)   
    ##     No Information Rate : 0.5           
    ##     P-Value [Acc > NIR] : 0.0002441     
    ##                                         
    ##                   Kappa : 1             
    ##                                         
    ##  Mcnemar's Test P-Value : NA            
    ##                                         
    ##             Sensitivity : 1.0           
    ##             Specificity : 1.0           
    ##          Pos Pred Value : 1.0           
    ##          Neg Pred Value : 1.0           
    ##              Prevalence : 0.5           
    ##          Detection Rate : 0.5           
    ##    Detection Prevalence : 0.5           
    ##       Balanced Accuracy : 1.0           
    ##                                         
    ##        'Positive' Class : P. aracouchini
    ## 

##### Validação cruzada repetida - repeatedcv

``` r
ctrlrepeatcv <-
  trainControl(
    method = "repeatedcv",
    number = 10,
     repeats = 10,
    savePredictions = "final")
```

``` r
plsfitcv100rptcv <-
  train(
    dado1_receita, treino,
    method = "pls",
    metric = "Accuracy",
    trControl = ctrlrepeatcv,
    tuneLength = 10,
    verbose = TRUE
  )
```

``` r
# Check CV profile
print(plsfitcv100rptcv)
```

    ## Partial Least Squares 
    ## 
    ##   36 samples
    ## 1561 predictors
    ##    2 classes: 'P. aracouchini', 'P. calanense' 
    ## 
    ## Recipe steps:  
    ## Resampling: Cross-Validated (10 fold, repeated 10 times) 
    ## Summary of sample sizes: 32, 33, 33, 32, 32, 32, ... 
    ## Resampling results across tuning parameters:
    ## 
    ##   ncomp  Accuracy  Kappa
    ##    1     1         1    
    ##    2     1         1    
    ##    3     1         1    
    ##    4     1         1    
    ##    5     1         1    
    ##    6     1         1    
    ##    7     1         1    
    ##    8     1         1    
    ##    9     1         1    
    ##   10     1         1    
    ## 
    ## Accuracy was used to select the optimal model using the largest value.
    ## The final value used for the model was ncomp = 1.

``` r
plot(plsfitcv100rptcv)
```

![](home_files/figure-gfm/unnamed-chunk-34-1.png)<!-- -->

###### Predição de amostras do conjunto teste

``` r
# vamos predizer as amostras
preditos100rptcv <- predict(plsfitcv100rptcv, newdata = teste_processado)
confusionMatrix(data = preditos100rptcv, reference = teste_processado$SP1)
```

    ## Confusion Matrix and Statistics
    ## 
    ##                 Reference
    ## Prediction       P. aracouchini P. calanense
    ##   P. aracouchini              6            0
    ##   P. calanense                0            6
    ##                                         
    ##                Accuracy : 1             
    ##                  95% CI : (0.7354, 1)   
    ##     No Information Rate : 0.5           
    ##     P-Value [Acc > NIR] : 0.0002441     
    ##                                         
    ##                   Kappa : 1             
    ##                                         
    ##  Mcnemar's Test P-Value : NA            
    ##                                         
    ##             Sensitivity : 1.0           
    ##             Specificity : 1.0           
    ##          Pos Pred Value : 1.0           
    ##          Neg Pred Value : 1.0           
    ##              Prevalence : 0.5           
    ##          Detection Rate : 0.5           
    ##    Detection Prevalence : 0.5           
    ##       Balanced Accuracy : 1.0           
    ##                                         
    ##        'Positive' Class : P. aracouchini
    ## 
