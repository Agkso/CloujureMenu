(ns integrador.core
    (:gen-class)
    (:require [clojure.string :as str]))

(def alunos (atom []))
(defn cadastrar-alunos []
  (println "\n=== Cadastro de Alunos ===")
  (loop []
    (print "Digite o nome do aluno (ou ENTER para parar): ")
    (flush)
    (let [nome (read-line)]
      (if (str/blank? nome)
        (println "\nCadastro encerrado.")
        (do
          (print "Digite a nota: ") (flush)
          (let [nota (Double/parseDouble (read-line))
                novo-aluno {:nome nome :nota nota}]
            (swap! alunos conj novo-aluno) ;; adiciona ao vetor global
            (recur)))))))

(defn relatorio-notas []
  (println "\n=== Relatório de Notas ===")
  (if (empty? @alunos)
    (println "Nenhum aluno cadastrado.")
    (do
      (let [alunos-com-status
            (map #(assoc % :status (if (>= (:nota %) 6) "Aprovado" "Reprovado"))
                 @alunos)
            aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
            media (/ (reduce + (map :nota alunos-com-status))
                     (count alunos-com-status))]
        (println "\n--- Alunos Aprovados ---")
        (doseq [a aprovados]
          (println (:nome a) "- Nota:" (:nota a) "- Status:" (:status a)))
        (println "\nMédia geral da turma:" (format "%.2f" media))))))

(defn estatisticas-gerais []
  (println "\n=== Estatísticas Gerais ===")
  (if (empty? @alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-com-status
          (map #(assoc % :status (if (>= (:nota %) 6) "Aprovado" "Reprovado"))
               @alunos)
          total (count alunos-com-status)
          aprovados (count (filter #(= (:status %) "Aprovado") alunos-com-status))
          reprovados (- total aprovados)
          notas (map :nota alunos-com-status)
          maior (apply max notas)
          menor (apply min notas)
          media (/ (reduce + notas) total)]
      (println "Total de alunos:" total)
      (println "Aprovados:" aprovados)
      (println "Reprovados:" reprovados)
      (println "Maior nota:" maior)
      (println "Menor nota:" menor)
      (println (format "Média geral da turma: %.2f" media)))))

(defn buscar-aluno []
  (print "\nDigite o nome do aluno para buscar: ")
  (flush)
  (let [busca (str/lower-case (read-line))
        alunos-com-status
        (map #(assoc % :status (if (>= (:nota %) 6) "Aprovado" "Reprovado"))
             @alunos)
        resultado (filter #(= (str/lower-case (:nome %)) busca) alunos-com-status)]
    (if (empty? resultado)
      (println "Aluno não encontrado.")
      (doseq [a resultado]
        (println "Aluno:" (:nome a)
                 "| Nota:" (:nota a)
                 "| Status:" (:status a))))))

(defn mostrar-menu []
  (println "\n===========================")
  (println "        MENU PRINCIPAL     ")
  (println "===========================")
  (println "1. Cadastrar alunos")
  (println "2. Relatório de notas")
  (println "3. Estatísticas gerais")
  (println "4. Buscar aluno pelo nome")
  (println "5. Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn ler-opcao []
  (read-line))

(defn executar-opcao [opcao]
  (case opcao
        "1" (cadastrar-alunos)
        "2" (relatorio-notas)
        "3" (estatisticas-gerais)
        "4" (buscar-aluno)
        "5" (println "Saindo... até logo!")
        (println "Opção inválida!")))

(defn -main []
  (loop []
    (mostrar-menu)
    (let [op (ler-opcao)]
      (executar-opcao op)
      (when (not= op "5")
            (recur)))))
