Breve tutorial de análises com dados NIR
================
Ricardo de Oliveira Perdiz
2021-02-17 (Atualizado por último: 2021-04-28)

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
library("tidymodels")
library("purrr")
library("tidyr")
library("MASS")
library("pls")
```

## Lê dados

Vou utilizar o conjunto de dados `nir_data`, um subconjunto proveniente
de minha tese de doutorado (R. O. Perdiz 2020), e que acompanha o pacote
`NIRtools` (Ricardo Oliveira Perdiz 2021) para servir como exemplo para
as análises neste tutorial. Vale ressaltar que esse conjunto de dados é
**extremamente pequeno**, por isso desconsidere os resultados das
análises. Ele servirá apenas de guia para abordar os procedimentos aqui
abordados.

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

Vamos utilizar aqui as funcionalidades do pacote `tidymodels` (Kuhn e
Wickham 2020b). Vou estabelecer uma `seed` para que vocês cheguem ao
mesmo resultado, caso utilizem estas “receitas” durante o aprendizado do
tutorial.

``` r
set.seed(221015)
```

Para separar os dados em conjunto treino e teste, utilizamos três
funções:

-   `initial_split()` do pacote `rsample` (Kuhn, Chow, e Wickham 2020),
    que é carregado automaticamente ao se chamar o pacote `tidymodels`
    (Kuhn e Wickham 2020b) - esta função cria índices para separar o
    conjunto de dados em `treino` e `teste`. Por padrão, a função divide
    o conjunto de dados em 75% para `treino` e 25% para `teste`. Caso
    você queira outra proporção, altere o argumento `prop`. Em caso de
    dúvida, veja o `?` desta função executando o comando
    `?initial_split`.

``` r
dado1_split <- initial_split(dado1, strata = "SP1")
```

-   funções `training()` e `testing()`, ambas do mesmo pacote
    `rsample` - ambas recebem o objeto criado com a função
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

Vou utilizar abaixo o ambiente de pré-processamento do pacote `recipes`
(Kuhn e Wickham 2020a). Ele facilita a criação de “receitas” que
permitem a criação e documentação de conjuntos de dados para serem
utilizados posteriormente em análises do `tidymodels`, permitindo ao
usuário um fluxo contínuo de análise de dados e a facilidade na
reutilização do mesmo conjunto de dados para diversas análises.
Recomendo o aprendizado destas novas (algumas não tão novas, como é o
caso do pacote `caret` (Kuhn 2020)) ferramentas de pré-processamento e
análise de dados em R.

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
encadeamento de ações proporcionado pelo operador `%>%` do pacote
`magrittr` (Bache e Wickham 2020), o texto ficaria mais limpo. Porém,
devo admitir que isto é uma questão de preferência. Aos interessados,
sugiro ler o texto [Base R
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
dado1_receita
```

### Conjuntos `treino` e `teste` pós-receita

``` r
teste_processado <- bake(dado1_receita, new_data = teste)
teste_processado
```

    ## # A tibble: 12 x 1,562
    ##    especimenid face    coletor     number X10001.03 X3999.64 X4003.497 X4007.354
    ##          <int> <fct>   <fct>        <int>     <dbl>    <dbl>     <dbl>     <dbl>
    ##  1       10194 abaxial Perdiz, R.…   2856     0.273    0.581     0.582     0.582
    ##  2       10194 adaxial Perdiz, R.…   2856     0.258    0.576     0.577     0.577
    ##  3       10196 adaxial Perdiz, R.…   2858     0.267    0.712     0.712     0.711
    ##  4       10196 abaxial Perdiz, R.…   2858     0.276    0.703     0.703     0.703
    ##  5       10196 adaxial Perdiz, R.…   2858     0.267    0.712     0.712     0.711
    ##  6       10197 abaxial Perdiz, R.…   2859     0.276    0.668     0.668     0.668
    ##  7       12647 adaxial Perdiz, R.…   3236     0.329    0.714     0.715     0.715
    ##  8       12647 adaxial Perdiz, R.…   3236     0.320    0.735     0.736     0.736
    ##  9       12648 abaxial Perdiz, R.…   3237     0.418    0.748     0.749     0.749
    ## 10       12648 abaxial Perdiz, R.…   3237     0.402    0.745     0.746     0.745
    ## 11       12650 adaxial Perdiz, R.…   3239     0.342    0.744     0.744     0.744
    ## 12       12650 abaxial Perdiz, R.…   3239     0.342    0.713     0.714     0.714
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
    ##    especimenid face    coletor     number X10001.03 X3999.64 X4003.497 X4007.354
    ##          <int> <fct>   <fct>        <int>     <dbl>    <dbl>     <dbl>     <dbl>
    ##  1       10194 abaxial Perdiz, R.…   2856     0.278    0.596     0.596     0.596
    ##  2       10194 adaxial Perdiz, R.…   2856     0.254    0.567     0.567     0.567
    ##  3       10194 adaxial Perdiz, R.…   2856     0.258    0.576     0.577     0.577
    ##  4       10194 abaxial Perdiz, R.…   2856     0.278    0.596     0.596     0.596
    ##  5       10194 adaxial Perdiz, R.…   2856     0.254    0.567     0.567     0.567
    ##  6       10194 abaxial Perdiz, R.…   2856     0.273    0.581     0.582     0.582
    ##  7       10196 abaxial Perdiz, R.…   2858     0.274    0.681     0.681     0.681
    ##  8       10196 adaxial Perdiz, R.…   2858     0.278    0.673     0.672     0.672
    ##  9       10196 abaxial Perdiz, R.…   2858     0.276    0.703     0.703     0.703
    ## 10       10196 abaxial Perdiz, R.…   2858     0.274    0.681     0.681     0.681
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

Para derivar espectros, precisaremos do pacote `prospectr` (Stevens,
Ramirez-Lopez, e Hans 2020). Primeiro, instale-o:

``` r
install.packages("prospectr")
```

Agora, lembre-se de carregá-lo:

``` r
library("prospectr")
```

    ## prospectr version 0.2.1 -- 'seville'

    ## check the github repository at: http://github.com/l-ramirez-lopez/prospectr

    ## 
    ## Attaching package: 'prospectr'

    ## The following object is masked from 'package:pls':
    ## 
    ##     msc

Tomando o conjunto `dado1` como exemplo, precisamos selecionar apenas as
variáveis NIR do conjunto de dados. Em nosso caso, as variáveis NIR
possuem a letra `X` precedendo o nome da variável. Podemos utilizar
tanto a função `select()` do pacote `dplyr` (Wickham et al. 2021):

``` r
variaveis_nir <- dplyr::select(dado1, starts_with("X"))
```

… quanto mesclar a função `grep()` com o indexador `[` no pacote base do
R:

``` r
variaveis_nir <- dado1[, grep("^X", names(dado1))]
```

Para derivar as variáveis NIR, utilizamos a função `savitzkyGolay()` do
pacote `prospectr`. A função pede a matriz, ou `data.frame`, contendo
apenas as variáveis de interesse no argumento `X`; ordem da derivada no
argumento `m`; ordem do polinômio no argumento `p`; e a janela no
argumento `w`. Recomendo que vejam o `?` da função para entender como
ela funciona:

``` r
?savitzkyGolay
```

``` r
derivada_m1_p3_w11 <- savitzkyGolay(
      X = variaveis_nir,
      m = 1,
      p = 3,
      w = 11
    )
derivada_m1_p3_w11[1:5, 1:5]
```

    ##        X4015.068     X4018.925    X4022.781    X4026.638    X4030.495
    ## [1,] -0.01928127 -0.0010994357 -0.001444311 -0.001804412 -0.002127605
    ## [2,] -0.01883717 -0.0009765530 -0.001368026 -0.001742961 -0.002063381
    ## [3,] -0.01861778 -0.0009799171 -0.001270707 -0.001560611 -0.001826906
    ## [4,] -0.01915667 -0.0009731902 -0.001330068 -0.001678564 -0.001959641
    ## [5,] -0.01928127 -0.0010994357 -0.001444311 -0.001804412 -0.002127605

Uma maneira de derivar em uma escala maior é criar uma tabela com
combinações de valores e rodar um `for loop` para todas essas
combinações. Temos então:

``` r
# Combinacoes
### tamanho da janela sob o argumento `w`.
## valores para tamanho da janela
w_vals <- seq(3, 11, by = 2) # valores de w devem ser ímpares
###  ordem do polinômio sob o argumento `p`
p_vals <- 2:3
### ordem de diferenciação sob o argumento `m`
m_vals <- 1:2
# Create a list with these values
values_list <- list(w_vals, p_vals, m_vals)
# Create a data.frame containing all possible combinations
combinations <-
  do.call(expand.grid, values_list)
combinations$w <- combinations$Var1
combinations$p <- combinations$Var2
combinations$m <- combinations$Var3
combinations$Var1 <- NULL
combinations$Var2 <- NULL
combinations$Var3 <- NULL
attr(combinations,"out.attrs") <-  NULL
combinations <- combinations %>%
  dplyr::filter(w > p) %>% 
  dplyr::arrange(p)
combinations
```

    ##     w p m
    ## 1   3 2 1
    ## 2   5 2 1
    ## 3   7 2 1
    ## 4   9 2 1
    ## 5  11 2 1
    ## 6   3 2 2
    ## 7   5 2 2
    ## 8   7 2 2
    ## 9   9 2 2
    ## 10 11 2 2
    ## 11  5 3 1
    ## 12  7 3 1
    ## 13  9 3 1
    ## 14 11 3 1
    ## 15  5 3 2
    ## 16  7 3 2
    ## 17  9 3 2
    ## 18 11 3 2

Depois executamos o `for loop` e estocamos os resultados em uma lista,
por exemplo:

``` r
combinations$resultado <- as.list(NA)
for (i in seq_along(combinations$p)) {
  # i = 1
  sg_combs <- combinations[i,]
  
  spec_sg <- savitzkyGolay(
      X = variaveis_nir,
      m = sg_combs$m,
      p = sg_combs$p,
      w = sg_combs$w
    )
  
  # Converte spec_sg para data.frame
  spec_sg <- as.data.frame(spec_sg)
  
  combinations$resultado[[i]] <- spec_sg

}
```

``` r
combinations[1, ]
```

Cinco primeiras linhas e cinco primeiras colunas da combinação 1 da
tabela `combinations`:

``` r
combinations$resultado[[1]][1:5, 1:5]
```

    ##    X3999.64 X4003.497   X4007.354   X4011.211   X4015.068
    ## 1 0.1593909 5.820e-05 -0.00015370 -0.00030330 -0.00070510
    ## 2 0.1566016 5.215e-05 -0.00001640 -0.00014955 -0.00059610
    ## 3 0.1543736 1.365e-04 -0.00010265 -0.00030430 -0.00064965
    ## 4 0.1592421 9.990e-05 -0.00005970 -0.00024620 -0.00055785
    ## 5 0.1593909 5.820e-05 -0.00015370 -0.00030330 -0.00070510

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

![](home_files/figure-gfm/unnamed-chunk-39-1.png)<!-- -->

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

![](home_files/figure-gfm/unnamed-chunk-45-1.png)<!-- -->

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

# Referências

<div id="refs" class="references csl-bib-body hanging-indent">

<div id="ref-R-magrittr" class="csl-entry">

Bache, Stefan Milton, e Hadley Wickham. 2020. *magrittr: A Forward-Pipe
Operator for R*. <https://CRAN.R-project.org/package=magrittr>.

</div>

<div id="ref-R-caret" class="csl-entry">

Kuhn, Max. 2020. *caret: Classification and Regression Training*.
<https://github.com/topepo/caret/>.

</div>

<div id="ref-R-rsample" class="csl-entry">

Kuhn, Max, Fanny Chow, e Hadley Wickham. 2020. *rsample: General
Resampling Infrastructure*.
<https://CRAN.R-project.org/package=rsample>.

</div>

<div id="ref-R-recipes" class="csl-entry">

Kuhn, Max, e Hadley Wickham. 2020a. *recipes: Preprocessing Tools to
Create Design Matrices*. <https://CRAN.R-project.org/package=recipes>.

</div>

<div id="ref-R-tidymodels" class="csl-entry">

———. 2020b. *tidymodels: Easily Install and Load the Tidymodels
Packages*. <https://CRAN.R-project.org/package=tidymodels>.

</div>

<div id="ref-Perdiz2020" class="csl-entry">

Perdiz, R. O. 2020. “Delimitação específica e filogeografia do complexo
*Protium aracouchini* (Aubl.) Marchand (Burseraceae)”. Tese de
doutorado, Manaus, Amazonas, Brasil: Programa de pós-graduação em
Ciências Biológicas (Botânica), Instituto Nacional de Pesquisas da
Amazônia. <https://repositorio.inpa.gov.br/handle/1/36948>.

</div>

<div id="ref-R-NIRtools" class="csl-entry">

Perdiz, Ricardo Oliveira. 2021. *NIRtools: Tools to deal with near
infrared (NIR) spectrocospy data*.
<https://github.com/ricoperdiz/NIRtools>.

</div>

<div id="ref-R-prospectr" class="csl-entry">

Stevens, Antoine, Leonardo Ramirez-Lopez, e Guillaume Hans. 2020.
*prospectr: Miscellaneous Functions for Processing and Sample Selection
of Spectroscopic Data*. <https://github.com/l-ramirez-lopez/prospectr>.

</div>

<div id="ref-R-dplyr" class="csl-entry">

Wickham, Hadley, Romain François, Lionel Henry, e Kirill Müller. 2021.
*dplyr: A Grammar of Data Manipulation*.
<https://CRAN.R-project.org/package=dplyr>.

</div>

</div>
