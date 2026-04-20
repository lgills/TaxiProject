# ============================================================
# RAG IN R WITH:
# - ragnar
# - Hugging Face sentence embedding model
# - Hugging Face chat model
# - vector search only
# ============================================================

#install.packages(c("ragnar", "ellmer", "httr2"))

library(ragnar)
library(ellmer)
library(httr2)

hf_token <- Sys.getenv("HUGGINGFACE_API_KEY")
if (hf_token == "") stop("HUGGINGFACE_API_KEY is not set.")

# optional: start fresh
if (file.exists("my_hf_rag.duckdb")) file.remove("my_hf_rag.duckdb")
if (file.exists("my_hf_rag.duckdb.wal")) file.remove("my_hf_rag.duckdb.wal")

# all-MiniLM-L6-v2 is a sentence embedding model; its output size is 384
embedding_dim <- 384

store <- ragnar_store_create(
  "my_hf_rag.duckdb",
  embed = function(texts) {
    hf_token <- Sys.getenv("HUGGINGFACE_API_KEY")
    if (hf_token == "") stop("HUGGINGFACE_API_KEY is not set.")
    
    if (length(texts) == 0) {
      return(matrix(numeric(0), nrow = 0, ncol = 384))
    }
    
    embed_one <- function(txt) {
      resp <- httr2::request(
        "https://router.huggingface.co/hf-inference/models/sentence-transformers/all-MiniLM-L6-v2/pipeline/feature-extraction"
      ) |>
        httr2::req_headers(
          Authorization = paste("Bearer", hf_token),
          `Content-Type` = "application/json"
        ) |>
        httr2::req_body_json(list(
          inputs = txt
        )) |>
        httr2::req_timeout(60) |>
        httr2::req_perform()
      
      out <- httr2::resp_body_json(resp, simplifyVector = TRUE)
      
      # Case 1: already one embedding vector
      if (is.numeric(out)) {
        vec <- out
        
        # Case 2: token matrix -> mean pool across tokens
      } else if (is.matrix(out)) {
        vec <- colMeans(out)
        
        # Case 3: 3D array -> batch x tokens x hidden
      } else if (is.array(out) && length(dim(out)) == 3) {
        token_mat <- out[1, , ]
        vec <- colMeans(token_mat)
        
        # Case 4: list of token vectors
      } else if (is.list(out)) {
        token_mat <- do.call(rbind, out)
        vec <- colMeans(token_mat)
        
      } else {
        stop("Unexpected embedding output shape from Hugging Face.")
      }
      
      if (length(vec) != 384) {
        stop(paste0("Embedding length was ", length(vec), " but expected 384."))
      }
      
      as.numeric(vec)
    }
    
    emb <- t(vapply(texts, embed_one, numeric(384)))
    unname(emb)
  }
)

# -----------------------------
# INGEST DOCUMENTS
# -----------------------------
paths <- "C:/Users/bboym/OneDrive/Documents/SMU_School/DS_6306/Taxi Project/taxi_knowledge.txt"

for (path in paths) {
  message("Reading: ", path)
  chunks <- path |>
    read_as_markdown() |>
    markdown_chunk()
  ragnar_store_insert(store, chunks)
}

ragnar_store_build_index(store)

# -----------------------------
# CHAT MODEL
# -----------------------------
chat <- chat_huggingface(
  model = "meta-llama/Llama-3.1-8B-Instruct",
  system_prompt = paste(
    "You are a data analyis for NYC Yellow Taxi tip analysis project.",
    "Answer only from the retrieved context.",
    "If the answer is not in the context, say so clearly.",
    "When possible, mention the source."
  )
)

# -----------------------------
# RETRIEVAL: vector search only
# -----------------------------
retrieve_chunks <- function(store, question, top_k = 3) {
  ragnar_retrieve_vss(
    store,
    query = question,
    top_k = top_k
  )
}

# -----------------------------
# ASK RAG
# -----------------------------
ask_rag <- function(question, store, chat, top_k = 3) {
  retrieved <- retrieve_chunks(store, question, top_k = top_k)
  
  if (nrow(retrieved) == 0) {
    return("I could not retrieve any relevant context.")
  }
  
  origin_col <- if ("origin" %in% names(retrieved)) "origin" else NULL
  
  context_parts <- vapply(
    seq_len(nrow(retrieved)),
    function(i) {
      txt <- retrieved$text[i]
      src <- if (!is.null(origin_col)) retrieved[[origin_col]][i] else "unknown"
      paste0("SOURCE: ", src, "\n", txt)
    },
    character(1)
  )
  
  context <- paste(context_parts, collapse = "\n\n--------------------\n\n")
  
  prompt <- paste0(
    "Answer the question using only the context below.\n\n",
    "Question:\n", question, "\n\n",
    "Context:\n", context, "\n\n",
    "Instructions:\n",
    "- Be concise.\n",
    "- If the answer is not in the context, say that clearly.\n",
    "- Mention the source when helpful.\n"
  )
  
  chat$chat(prompt)
}

# -----------------------------
# TEST
# -----------------------------
#answer1 <- ask_rag("Which borough tips the most?",  store, chat)
#answer2 <- ask_rag("What was the model RMSE?",      store, chat)


#print(answer1)
#print(answer2)
