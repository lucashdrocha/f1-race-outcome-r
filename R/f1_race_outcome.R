##############################################################
# Fórmula 1 (2000-2021): o que determina o resultado de uma corrida?
# Autor: Lucas Rocha
#
# Pacotes: rpart (já vem com o R) e pROC -> install.packages("pROC")
# Correr a partir da pasta principal do repositório:
#   RStudio: abrir f1-race-outcome-r.Rproj e fazer Source
#   Terminal: Rscript R/f1_race_outcome.R
# Dados: data/raw | Gráficos: images
##############################################################

library(rpart)
library(pROC)

# Mostra o gráfico no RStudio e guarda-o em images/
guardar_grafico = function(nome, desenhar, largura=1600, altura=1000){
  if(interactive()) desenhar()
  png(file.path("images", nome), width=largura, height=altura, res=160)
  desenhar()
  invisible(dev.off())
}

##############################################################
# 1. Importação e tratamento
##############################################################
resultados = read.csv("data/raw/results.csv", na.strings="\\N")
corridas = read.csv("data/raw/races.csv", na.strings="\\N")
pilotos = read.csv("data/raw/drivers.csv", na.strings="\\N")
equipas = read.csv("data/raw/constructors.csv", na.strings="\\N")
estados = read.csv("data/raw/status.csv", na.strings="\\N")

print(sapply(list(resultados=resultados, corridas=corridas, pilotos=pilotos,
                  equipas=equipas, estados=estados), dim))

f1 = resultados
pos = match(f1$raceId, corridas$raceId)
f1$ano = corridas$year[pos]
f1$ronda = corridas$round[pos]
f1$gp = corridas$name[pos]
f1$piloto = paste(pilotos$forename, pilotos$surname)[match(f1$driverId, pilotos$driverId)]
f1$equipa = equipas$name[match(f1$constructorId, equipas$constructorId)]
f1$estado = estados$status[match(f1$statusId, estados$statusId)]

##############################################################
# 2. Estudo dos campos
##############################################################
str(f1)
print(summary(f1[, c("ano", "grid", "position", "positionOrder", "points", "laps")]))
print(colSums(is.na(f1)))
print(sort(table(f1$estado), decreasing=TRUE)[1:10])

##############################################################
# 3. Limpeza e modificação das colunas
##############################################################
f1 = f1[f1$ano >= 2000, ]
f1 = f1[, c("raceId", "ano", "ronda", "gp", "driverId", "piloto", "constructorId",
            "equipa", "grid", "positionOrder", "position", "points", "laps", "estado")]
names(f1)[names(f1) == "positionOrder"] = "posicao"

cat(paste("Linhas:", nrow(f1)),
    paste("Corridas:", length(unique(f1$raceId))),
    paste("Épocas:", min(f1$ano), "a", max(f1$ano)),
    paste("Pilotos:", length(unique(f1$driverId))),
    paste("Equipas:", length(unique(f1$constructorId))),
    paste("Linhas duplicadas:", sum(duplicated(f1[, c("raceId", "driverId")]))),
    paste("Partidas da pit lane (grid = 0):", sum(f1$grid == 0)),
    paste("Não classificados (position = NA):", sum(is.na(f1$position))),
    sep="\n")

grid_max = ave(f1$grid, f1$raceId, FUN=max)
f1$grid_corr = ifelse(f1$grid == 0, grid_max + 1, f1$grid)
f1$classificado = !is.na(f1$position)
f1$vitoria = as.integer(f1$posicao == 1)
f1$podio = as.integer(f1$posicao <= 3)
print(summary(f1[, c("grid_corr", "posicao", "classificado", "vitoria", "podio")]))

guardar_grafico("01_distribuicoes.png", function(){
  par(mfrow=c(2, 2))
  hist(f1$grid_corr, breaks=seq(0, 26, 2), main="Posição na grelha", xlab="Grelha", ylab="Frequência", col="lightblue")
  hist(f1$posicao, breaks=seq(0, 26, 2), main="Posição final", xlab="Posição", ylab="Frequência", col="lightgreen")
  hist(f1$laps, main="Voltas completadas", xlab="Voltas", ylab="Frequência", col="lightyellow")
  barplot(table(f1$ano), main="Resultados por época", xlab="Ano", ylab="Número de pilotos", col="lightgray", las=2, cex.names=0.7)
  par(mfrow=c(1, 1))
})

##############################################################
# 4. Questões de BI
##############################################################
# BI1. Quanto vale a posição na grelha?
f1$grid_grupo = pmin(f1$grid_corr, 10)
vitorias_grid = tapply(f1$vitoria, f1$grid_grupo, mean) * 100
podios_grid = tapply(f1$podio, f1$grid_grupo, mean) * 100
posicao_grid = tapply(f1$posicao[f1$classificado], f1$grid_grupo[f1$classificado], mean)
tabela_grid = data.frame(grelha=c(1:9, "10+"), vitorias=round(vitorias_grid, 1),
                         podios=round(podios_grid, 1), posicao_media=round(posicao_grid, 1))
print(tabela_grid, row.names=FALSE)

guardar_grafico("02_valor_da_grelha.png", function(){
  par(mfrow=c(1, 2))
  barplot(rbind(vitorias_grid, podios_grid), beside=TRUE, names.arg=tabela_grid$grelha,
          col=c("gold", "steelblue"), main="Vitórias e pódios por posição na grelha",
          xlab="Posição na grelha", ylab="% das partidas")
  legend("topright", legend=c("Vitória", "Pódio"), fill=c("gold", "steelblue"), bty="n")
  plot(1:10, posicao_grid, type="b", pch=19, col="firebrick", xaxt="n",
       main="Posição final média (só classificados)", xlab="Posição na grelha", ylab="Posição final média")
  axis(1, at=1:10, labels=tabela_grid$grelha)
  abline(0, 1, lty=2, col="gray")
  par(mfrow=c(1, 1))
}, altura=800)

# BI2. A fiabilidade melhorou ao longo dos anos?
abandono_ano = tapply(!f1$classificado, f1$ano, mean) * 100
print(round(abandono_ano, 1))

anos = as.numeric(names(abandono_ano))
tendencia = lm(abandono_ano ~ anos)
cat(paste("Variação média por ano (pontos percentuais):", round(coef(tendencia)[2], 2)))

guardar_grafico("03_abandonos_por_epoca.png", function(){
  plot(anos, abandono_ano, type="b", pch=19, col="steelblue",
       main="Pilotos não classificados por época", xlab="Ano", ylab="% de pilotos não classificados")
  abline(tendencia, col="firebrick", lty=2)
}, altura=900)

acidentes = c("Collision", "Accident", "Spun off", "Collision damage")
f1$causa = ifelse(f1$classificado, NA, ifelse(f1$estado %in% acidentes, "Acidente",
                  ifelse(f1$estado %in% c("Disqualified", "Withdrew"), "Desclassificação/desistência",
                         "Falha técnica ou outra")))
f1$periodo = ifelse(f1$ano <= 2010, "2000-2010", "2011-2021")
partidas = table(f1$periodo)
causas = table(f1$causa, f1$periodo)
print(round(sweep(causas, 2, partidas, "/") * 100, 1))

##############################################################
# 5. Questões de BA
##############################################################
# Variáveis conhecidas antes da corrida
med_piloto = aggregate(posicao ~ ano + driverId, data=f1, FUN=mean)
med_equipa = aggregate(posicao ~ ano + constructorId, data=f1, FUN=mean)
f1$piloto_ant = med_piloto$posicao[match(paste(f1$ano - 1, f1$driverId),
                                         paste(med_piloto$ano, med_piloto$driverId))]
f1$equipa_ant = med_equipa$posicao[match(paste(f1$ano - 1, f1$constructorId),
                                         paste(med_equipa$ano, med_equipa$constructorId))]
f1$equipa_grid = ave(f1$grid_corr, f1$raceId, f1$constructorId, FUN=mean)

dados = f1[f1$ano >= 2001, ]
dados$piloto_ant[is.na(dados$piloto_ant)] = mean(dados$piloto_ant, na.rm=TRUE)
dados$equipa_ant[is.na(dados$equipa_ant)] = mean(dados$equipa_ant, na.rm=TRUE)

set.seed(123)
dados = dados[sample(nrow(dados)), ]
n_treino = round(0.7 * nrow(dados))
treino = dados[1:n_treino, ]
teste = dados[(n_treino + 1):nrow(dados), ]
print(c(treino=nrow(treino), teste=nrow(teste)))

# BA1. Que posição final terá um piloto que termina a corrida? (regressão linear)
treino_c = treino[treino$classificado, ]
teste_c = teste[teste$classificado, ]

r2 = function(modelo){
  previsto = predict(modelo, newdata=teste_c)
  1 - sum((teste_c$posicao - previsto)^2) / sum((teste_c$posicao - mean(teste_c$posicao))^2)
}

modelo_base = lm(posicao ~ grid_corr, data=treino_c)
modelo_lm = lm(posicao ~ grid_corr + equipa_grid + equipa_ant + piloto_ant, data=treino_c)
print(summary(modelo_lm))

previsto_lm = predict(modelo_lm, newdata=teste_c)
cat(paste("R2 de teste, só com a grelha:", round(r2(modelo_base), 3)),
    paste("R2 de teste, modelo completo:", round(r2(modelo_lm), 3)),
    paste("Erro médio absoluto (lugares):", round(mean(abs(teste_c$posicao - previsto_lm)), 2)),
    paste("Previsões com erro até 2 lugares:",
          round(mean(abs(teste_c$posicao - previsto_lm) <= 2) * 100, 1), "%"),
    sep="\n")

guardar_grafico("04_real_vs_previsto.png", function(){
  plot(teste_c$posicao, previsto_lm, pch=20, col=adjustcolor("steelblue", alpha.f=0.3),
       main="Posição real vs posição prevista (teste)", xlab="Posição real", ylab="Posição prevista")
  abline(0, 1, col="firebrick", lwd=2)
})

# BA2. Quem chega ao pódio? (árvore de decisão)
arvore = rpart(podio ~ grid_corr + equipa_grid + equipa_ant + piloto_ant,
               data=treino, method="class")
print(arvore)
print(arvore$variable.importance)

guardar_grafico("05_arvore_podio.png", function(){
  plot(arvore, uniform=TRUE, margin=0.1, main="Árvore de decisão: pódio (1 = sim)")
  text(arvore, use.n=TRUE, cex=0.7)
})

prob_podio = predict(arvore, newdata=teste, type="prob")[, 2]
curva_roc = roc(teste$podio, prob_podio, levels=c(0, 1), direction="<", quiet=TRUE)
cat(paste("AUC:", round(auc(curva_roc), 3)),
    paste("Pódios no teste:", round(mean(teste$podio) * 100, 1), "%"),
    sep="\n")

guardar_grafico("06_curva_roc.png", function(){
  plot(curva_roc, legacy.axes=TRUE, col="steelblue", lwd=2, main="Curva ROC: pódio (teste)",
       xlab="1 - Especificidade", ylab="Sensibilidade")
  legend("bottomright", legend=paste("AUC =", round(auc(curva_roc), 3)), bty="n")
}, largura=1100, altura=1100)

avaliar = function(limiar){
  previsto = as.integer(prob_podio >= limiar)
  print(table(real=teste$podio, previsto=previsto))
  cat(paste("Limiar", limiar, "- exatidão:", round(mean(previsto == teste$podio), 3)),
      paste("Sensibilidade:", round(sum(previsto == 1 & teste$podio == 1) / sum(teste$podio == 1), 3)),
      paste("Especificidade:", round(sum(previsto == 0 & teste$podio == 0) / sum(teste$podio == 0), 3)),
      sep="\n")
}
avaliar(0.5)
avaliar(0.3)

# Coluna gerada: probabilidade de pódio para todas as linhas
dados$prob_podio = predict(arvore, newdata=dados, type="prob")[, 2]
grupo = round(dados$prob_podio, 3)
print(data.frame(prob_prevista=sort(unique(grupo)), partidas=as.vector(table(grupo)),
                 podios_reais=round(as.vector(tapply(dados$podio, grupo, mean)), 3)))

##############################################################
# 6. Teste por época: treinar no passado, prever o futuro
##############################################################
# Teste mais exigente do que a divisão aleatória: treino 2001-2016,
# teste 2017-2021, sem corridas nem épocas repetidas nos dois lados.
epocas = f1[f1$ano >= 2001, ]
treino_t = epocas[epocas$ano <= 2016, ]
teste_t = epocas[epocas$ano > 2016, ]

# Sem época anterior: usa-se a média do treino (o teste não entra na conta)
for(v in c("piloto_ant", "equipa_ant")){
  media_treino = mean(treino_t[[v]], na.rm=TRUE)
  treino_t[[v]][is.na(treino_t[[v]])] = media_treino
  teste_t[[v]][is.na(teste_t[[v]])] = media_treino
}
print(c(treino=nrow(treino_t), teste=nrow(teste_t)))

# Posição final (regressão linear, só classificados)
treino_tc = treino_t[treino_t$classificado, ]
teste_tc = teste_t[teste_t$classificado, ]
base_t = lm(posicao ~ grid_corr, data=treino_tc)
modelo_t = lm(posicao ~ grid_corr + equipa_grid + equipa_ant + piloto_ant, data=treino_tc)
erro_t = teste_tc$posicao - predict(modelo_t, newdata=teste_tc)
r2_t = function(modelo){
  previsto = predict(modelo, newdata=teste_tc)
  1 - sum((teste_tc$posicao - previsto)^2) / sum((teste_tc$posicao - mean(teste_tc$posicao))^2)
}
cat(paste("Por época - R2 só com a grelha:", round(r2_t(base_t), 3)),
    paste("Por época - R2 modelo completo:", round(r2_t(modelo_t), 3)),
    paste("Por época - erro médio absoluto (lugares):", round(mean(abs(erro_t)), 2)),
    sep="\n")

# Pódio (árvore de decisão)
arvore_t = rpart(podio ~ grid_corr + equipa_grid + equipa_ant + piloto_ant,
                 data=treino_t, method="class")
prob_t = predict(arvore_t, newdata=teste_t, type="prob")[, 2]
roc_t = roc(teste_t$podio, prob_t, levels=c(0, 1), direction="<", quiet=TRUE)
cat(paste("Por época - AUC:", round(auc(roc_t), 3)),
    paste("Por época - pódios no teste:", round(mean(teste_t$podio) * 100, 1), "%"),
    sep="\n")
for(limiar in c(0.5, 0.3)){
  previsto = as.integer(prob_t >= limiar)
  print(table(real=teste_t$podio, previsto=previsto))
  cat(paste("Por época - limiar", limiar, "- exatidão:", round(mean(previsto == teste_t$podio), 3)),
      paste("Sensibilidade:", round(sum(previsto == 1 & teste_t$podio == 1) / sum(teste_t$podio == 1), 3)),
      paste("Especificidade:", round(sum(previsto == 0 & teste_t$podio == 0) / sum(teste_t$podio == 0), 3)),
      sep="\n")
}
