
$testDir = "tests/interpreter"

# Cria o diretório caso não exista
New-Item -ItemType Directory -Force -Path $testDir | Out-Null

$tests = @{
    "arithmetic.hsb" = @'
a = 10
b = 5

soma = a + b
subtracao = a - b
multiplicacao = a * b
divisao = a / b

resultado = 10
resultado += 5
resultado *= 2
'@

    "logical.hsb" = @'
a = 10
b = 5

maior = a > b
menor = a < b
igual = a == b
diferente = a != b

condicao1 = maior && !igual
condicao2 = menor || igual
'@

    "conditionals.hsb" = @'
a = 10

simples = if a > 5 then 1 else 0

aninhado = if a > 5
    then if a > 8 then 3 else 2
    else 1
'@

    "lists.hsb" = @'
lista1 = [1, 2, 3]
lista2 = 4 : 5 : []
lista3 = lista1 ++ lista2
lista4 = 10 : lista3

primeiro = lista1[1]
ultimo = lista3[5]

listaAninhada = [[1, 2], [3, 4]]
'@

    "functions.hsb" = @'
dobro :: Int -> Int
dobro x = x * 2

quadrado :: Int -> Int
quadrado x = x * x

fatorial :: Int -> Int
fatorial n =
    if n == 0 then 1 else n * fatorial(n - 1)

resultado1 = dobro(10)
resultado2 = quadrado(5)
resultado3 = fatorial(5)
'@

    "scope.hsb" = @'
x = 10

resultado = let
    x = 20
    y = 30
    z = x + y
    in z * 2
'@

    "errors.hsb" = @'
-- Arquivo reservado para testes de erros.
-- Exemplos de casos inválidos devem ser testados individualmente,
-- pois a execução deve parar no primeiro erro.
'@
}

foreach ($test in $tests.GetEnumerator()) {
    $path = Join-Path $testDir $test.Key

    Set-Content -Path $path -Value $test.Value -Encoding utf8

    Write-Host "Criado: $path" -ForegroundColor Green
}

Write-Host "`nTestes de interpretador gerados com sucesso!" -ForegroundColor Cyan
