# Carregar pacotes necessários
library(zip)

# Definir os diretórios
input_dir <- "/mnt/708AC92B8AC8EEA2/R/hand_bacias"
output_dir <- "/home/labcem/Documentos/hand_zipados"

# Criar o diretório de saída se não existir
if (!dir.exists(output_dir)) {
  dir.create(output_dir)
}

# Listar todos os arquivos .tif no diretório de entrada
tif_files <- list.files(input_dir, pattern = "\\.tif$", full.names = TRUE)

# Verificar se há arquivos .tif para processar
if (length(tif_files) == 0) {
  message("Nenhum arquivo .tif encontrado na pasta 'hand_bacias'.")
} else {
  # Iterar sobre cada arquivo .tif e zipá-lo individualmente
  for (file_path in tif_files) {
    # Obter o nome base do arquivo (sem o caminho e a extensão)
    file_name_base <- tools::file_path_sans_ext(basename(file_path))
    
    # Definir o nome do arquivo zip de saída
    zip_file_name <- file.path(output_dir, paste0(file_name_base, ".zip"))
    
    # Verificar se o arquivo zip já existe
    if (!file.exists(zip_file_name)) {
      # Criar o arquivo zip
      zip::zip(zipfile = zip_file_name, files = file_path)
      message(paste("Arquivo", basename(file_path), "zipado para", zip_file_name))
    } else {
      message(paste("Arquivo zip", basename(zip_file_name), "já existe. Pulando."))
    }
  }
  message("Todos os arquivos .tif foram zipados com sucesso.")
}
