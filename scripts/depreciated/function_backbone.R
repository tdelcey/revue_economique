build_dynamic_networks_bb <- function(nodes,
                                      directed_edges,
                                      source_id,
                                      target_id,
                                      time_variable = NULL,
                                      time_window = NULL,
                                      backbone_method = c("statistical", "structured"),
                                      statistical_method = c("sdsm", "fdsm", "fixedfill", "fixedfrow", "fixedcol"),
                                      alpha = alpha,
                                      cooccurrence_method = c("coupling_angle", "coupling_strength", "coupling_similarity"),
                                      edges_threshold = 1,
                                      overlapping_window = FALSE,
                                      compute_size = FALSE,
                                      keep_singleton = FALSE,
                                      filter_components = FALSE,
                                      ...,
                                      verbose = TRUE) {
  size <- node_size <- N <- method <- NULL
  
  
  # Making sure the table is a datatable
  nodes <- data.table::data.table(nodes)
  directed_edges <- data.table::data.table(directed_edges)
  backbone_methods = c("statistical", "structured")
  cooccurrence_methods <-
    c("coupling_angle",
      "coupling_strength",
      "coupling_similarity")
  statistical_methods <-
    c("sdsm", "fdsm", "fixedfill", "fixedfrow", "fixedcol")
  
  
  
  if (length(backbone_method) > 1) {
    cli::cli_abort(
      c(
        "You did not choose any method for extracting the backbone. You have to choose between: ",
        "*" = "\"statistical\";",
        "*" = "\"structured\"."
      )
    )
  }
  
  if (!backbone_method %in% backbone_methods) {
    cli::cli_abort(
      c(
        "You did not choose any method for extracting the backbone. You have to choose between: ",
        "*" = "\"statistical\";",
        "*" = "\"structured\";"
      )
    )
  }
  
  
  if (backbone_method == "structured") {
    # Checking various problems: lacking method,
    if (length(cooccurrence_method) > 1) {
      cli::cli_abort(
        c(
          "You did not choose any method for cooccurrence computation. You have to choose between: ",
          "*" = "\"coupling_angle\";",
          "*" = "\"coupling_strength\";",
          "*" = "\"coupling_similarity\"."
        )
      )
    }
    
    if (!cooccurrence_method %in% cooccurrence_methods) {
      cli::cli_abort(
        c(
          "You did not choose an existing method for cooccurrence computation. You have to choose between: ",
          "*" = "\"coupling_angle\";",
          "*" = "\"coupling_strength\";",
          "*" = "\"coupling_similarity\"."
        )
      )
    }
    
  }
  
  if (backbone_method == "statistical") {
    # Checking various problems: lacking method,
    if (length(statistical_method) > 1) {
      cli::cli_abort(
        c(
          "You did not choose any method for cooccurrence computation. You have to choose between: ",
          "*" = "\"sdsm\";",
          "*" = "\"fdsm\";",
          "*" = "\"fixedfill\".",
          "*" = "\"fixedfrow\".",
          "*" = "\"fixedcol\"."
        )
      )
    }
    
    if (!statistical_method %in% statistical_methods) {
      cli::cli_abort(
        c(
          "You did not choose an existing method for cooccurrence computation. You have to choose between: ",
          "*" = "\"sdsm\";",
          "*" = "\"fdsm\";",
          "*" = "\"fixedfill\".",
          "*" = "\"fixedfrow\".",
          "*" = "\"fixedcol\"."
        )
      )
    }
    
    if (is.null(alpha)) {
      cli::cli_abort("You did not choose an alpha for the chosen statistical backbone.")
    }
    
    if (nodes[, .N, source_id, env = list(source_id = source_id)][N > 1, .N] > 0) {
      cli::cli_alert_warning(
        "Some identifiers in your column {.field {source_id}} in your nodes table are not unique. You need only one row per node."
      )
    }
    
    if (!is.null(time_window) & is.null(time_variable)) {
      cli::cli_abort(
        "You cannot have a {.emph time_window} if you don't give any column with a temporal variable.
                          Put a column in {.emph time_variable} or remove the {.emph time_window}."
      )
    }
    
    # giving information on the method
    
    if (verbose == TRUE) {
      if (length(statistical_method > 0))
        cli::cli_alert_info(
          paste(
            "We extract the network backbone using the",
            statistical_method,
            "method."
          )
        )
      # cli::cli_alert_info("The method use for co-occurence is the {.emph {cooccurrence_method}} method.")
      # cli::cli_alert_info("The edge threshold is: {.val {edges_threshold}}.")
      if (keep_singleton == FALSE)
        cli::cli_alert_info("We remove the nodes that are alone with no edge. \n\n")
    }
    
    # let's extract the information we need
    Nodes_coupling <- data.table::copy(nodes)
    Nodes_coupling[, source_id := as.character(source_id),
                   env = list(source_id = source_id)]
    
    if (is.null(time_variable)) {
      time_variable <- "fake_column"
      Nodes_coupling[, time_variable := 1,
                     env = list(time_variable = time_variable)]
    }
    
    if (!target_id %in% colnames(Nodes_coupling) &
        compute_size == TRUE)
    {
      cli::cli_abort(
        "You don't have the column {.field {target_id}} in your nodes table. Set {.emph compute_size} to {.val FALSE}."
      )
    }
    
    if (compute_size == TRUE) {
      Nodes_coupling[, target_id := as.character(target_id),
                     env = list(target_id = target_id)]
    }
    
    Edges <- data.table::copy(directed_edges)
    Edges <- Edges[, .SD, .SDcols = c(source_id, target_id)]
    Edges[, c(source_id, target_id) := lapply(.SD, as.character), .SDcols = c(source_id, target_id)]
    
    ######################### Dynamics networks *********************
    
    # Find the time_window
    Nodes_coupling <-
      Nodes_coupling[order(time_variable), env = list(time_variable = time_variable)]
    Nodes_coupling[, time_variable := as.integer(time_variable),
                   env = list(time_variable = time_variable)]
    
    first_year <- Nodes_coupling[, min(as.integer(time_variable)),
                                 env = list(time_variable = time_variable)]
    last_year <- Nodes_coupling[, max(as.integer(time_variable)),
                                env = list(time_variable = time_variable)]
    
    if (!is.null(time_window)) {
      if (last_year - first_year + 1 < time_window) {
        cli::cli_alert_warning(
          "Your time window is larger than the number of distinct values of {.field {time_variable}}"
        )
      }
    }
    
    if (is.null(time_window)) {
      all_years <- first_year
      time_window <- last_year - first_year + 1
    } else {
      if (overlapping_window == TRUE) {
        last_year <- last_year - time_window + 1
        all_years <- first_year:last_year
      } else {
        all_years <- seq(first_year, last_year, by = time_window)
        if (all_years[length(all_years)] + (time_window - 1) > last_year) {
          cli::cli_warn(
            "Your last network is shorter than the other(s) because the cutting by time window does not give a round count.
                The last time unity in your data is {.val {last_year}}, but the upper limit of your last time window is
                {.val {all_years[length(all_years)] + (time_window - 1)}}."
          )
        }
      }
    }
    
    # Prepare our list
    tbl_coup_list <- list()
    
    for (Year in all_years) {
      nodes_of_the_year <-
        Nodes_coupling[time_variable >= Year &
                         time_variable < (Year + time_window),
                       env = list(time_variable = time_variable, Year = Year)]
      
      if (time_variable != "fake_column") {
        nodes_of_the_year[, time_window := paste0(Year, "-", Year + time_window - 1),
                          env = list(Year = Year)]
        if (verbose == TRUE)
          cli::cli_h1(
            "Generation of the network for the {.val {Year}}-{.val {Year + time_window - 1}} time window."
          )
      } else {
        nodes_of_the_year <- nodes_of_the_year[, -c("fake_column")]
      }
      
      edges_of_the_year <-
        Edges[source_id %in% nodes_of_the_year[, source_id],
              env = list(source_id = source_id)]
      
      
      
      # size of nodes
      if (compute_size == TRUE) {
        nb_cit <-
          edges_of_the_year[source_id %in% nodes_of_the_year[, source_id], .N, target_id,
                            env = list(source_id = source_id, target_id = target_id)]
        colnames(nb_cit)[colnames(nb_cit) == "N"] <- "node_size"
        
        if ("node_size" %in% colnames(Nodes_coupling) == TRUE)
        {
          cli::cli_warn(
            "You already have a column name {.field node_size}. The content of the column will be replaced."
          )
        }
        nodes_of_the_year <-
          data.table::merge.data.table(nodes_of_the_year,
                                       nb_cit,
                                       by = target_id,
                                       all.x = TRUE)
        
        nodes_of_the_year[is.na(node_size), node_size := 0]
      }
      
      
      
      # backbone
      
      if (backbone_method == "statistical") {
        
        # prepare backbone function 
        backbone_functions <-
          data.table::data.table(
            biblio_function = c(
              rlang::expr(backbone::sdsm),
              rlang::expr(backbone::fdsm),
              rlang::expr(backbone::fixedfrow),
              rlang::expr(backbone::fixedcol),
              rlang::expr(backbone::fixedfill)
            ),
            method = c("sdsm",
                       "fdsm",
                       "fixedfrow",
                       "fixedcol",
                       "fixedfill")
          )
        
        backbone_functions <-
          backbone_functions[method == statistical_method][["biblio_function"]][[1]]
        
      
        # transform edges into a igraph object to apply backbone functions
        # ref_bipartite <- edges_of_the_year[source_id %in% nodes_of_the_year[, source_id]]
        # ref_bipartite <- unique(ref_bipartite) %>% as.data.table()
        # ref_bipartite[,Id_key:=as.character(source_id)]
        # 
        # corpus_bipartite <- data.table(Id_key = unlist(ref_bipartite, use.names = FALSE))
        # corpus_bipartite <- unique(corpus_bipartite) %>% as.data.table()
        # 
        # # to add edges to nodes table
        # # corpus_bipartite[, type:=TRUE]
        # # corpus_bipartite[Id_key %in% ref_bipartite[,source_id], type:=FALSE]
        # 
        # bipartite_graph <- tbl_graph(nodes = corpus_bipartite, edges = ref_bipartite, directed = TRUE)
        # 
        # id_tbl <- bipartite_graph %>% activate(nodes) %>% as.data.table()
        # id_tbl[,name:=rownames(id_tbl)]
        # id_tbl[,source_id:=Id_key]
        # id_tbl[,target_id:=Id_key]
        # id_tbl[,to:=as.integer(name)]
        # id_tbl[,from:=as.integer(name)]
        # 
        # 
        # igraph <- as.igraph(bipartite_graph)


        # Evaluate the expression with actual data and parameters
        tryCatch({
          
          # using backbone with edgelist is simpler but lead to error in backbone function
          edges_of_the_year <-
            rlang::expr((!!backbone_functions)(
              B = as.data.frame(edges_of_the_year),
              alpha = rlang::inject(alpha)
            )) %>%
            eval() %>%
            as.data.table()

          edges_of_the_year[, source_id := from]
          edges_of_the_year[, target_it := to]


          # backbone <-
          #   rlang::expr((!!backbone_functions)(
          #     B = igraph,
          #     alpha = rlang::inject(alpha),
          #     class = "igraph"
          #   )) %>%
          #   eval()
          # 
          # tbl_backbone <- as_tbl_graph(backbone, directed=FALSE)
          # edges_of_the_year <- tbl_backbone %>% activate(edges) %>% as.data.table()
          # edges_of_the_year <- edges_of_the_year %>% left_join(id_tbl[,.(from,source_id)])
          # edges_of_the_year <- edges_of_the_year %>% left_join(id_tbl[,.(to,target_id)])
          # edges_of_the_year[,from:=source_id]
          # edges_of_the_year[,to:=target_id]


          
        }, error = function(e) {
          stop("Failed to apply backbone function ",
               backbone_method,
               ": ",
               e$message)
        })
      }
      
      
      # coupling
      if (backbone_method == "structured") {
        biblio_functions <-
          data.table::data.table(
            biblio_function = c(
              rlang::expr(biblionetwork::biblio_coupling),
              rlang::expr(biblionetwork::coupling_strength),
              rlang::expr(biblionetwork::coupling_similarity)
            ),
            method = c(
              "coupling_angle",
              "coupling_strength",
              "coupling_similarity"
            )
          )
        
        biblio_function <-
          biblio_functions[method == cooccurrence_method][["biblio_function"]][[1]]
        
        edges_of_the_year <-
          rlang::expr((!!biblio_function)(
            dt = edges_of_the_year,
            source = rlang::inject(source_id),
            ref = rlang::inject(target_id),
            weight_threshold = rlang::inject(edges_threshold)
          )
          ) %>%
          eval() 
      }
      
      
      
      # remove nodes with no edges
      if (keep_singleton == FALSE) {
        nodes_of_the_year <-
          nodes_of_the_year[source_id %in% edges_of_the_year$from |
                              source_id %in% edges_of_the_year$to, env = list(source_id = source_id)]
      }
      
      # make tbl
      if (length(all_years) == 1) {
        tbl_coup_list <- tidygraph::tbl_graph(
          nodes = nodes_of_the_year,
          edges = edges_of_the_year,
          directed = FALSE,
          node_key = source_id
        )
      } else {
        tbl_coup_list[[paste0(Year, "-", Year + time_window - 1)]] <-
          tidygraph::tbl_graph(
            nodes = nodes_of_the_year,
            edges = edges_of_the_year,
            directed = FALSE,
            node_key = source_id
          )
      }
    }
    if (filter_components == TRUE) {
      tbl_coup_list <- filter_components(tbl_coup_list, ...)
    }
    return (tbl_coup_list)
  }
}

#' @rdname build_dynamic_networks
#' @export

build_network <- function(nodes,
                          directed_edges,
                          source_id,
                          target_id,
                          cooccurrence_method = c("coupling_angle", "coupling_strength", "coupling_similarity"),
                          edges_threshold = 1,
                          compute_size = FALSE,
                          keep_singleton = FALSE,
                          filter_components = FALSE,
                          ...) {
  graph <- build_dynamic_networks(
    nodes = nodes,
    directed_edges = directed_edges,
    source_id = source_id,
    target_id = target_id,
    cooccurrence_method = cooccurrence_method,
    edges_threshold = edges_threshold,
    compute_size = compute_size,
    keep_singleton = keep_singleton,
    filter_components = FALSE,
    ...,
    verbose = FALSE
  )
  if (filter_components == TRUE)
    graph <- filter_components(graph, ...)
  return(graph)
}





#alex function


dynamics_backbone_networks <- function(corpus = Corpus, 
                                       references = refs, 
                                       source = "ID_Art", 
                                       target = "ItemID_Ref", 
                                       time_variable = "Annee_Bibliographique",
                                       time_window = 5,
                                       keep_singleton = FALSE,
                                       backbone_method = "sdsm",
                                       significance_level = .01,
                                       compute_size = TRUE)
{  
  #' This function create a list of tbl from a corpus and its references
  #' 
  #' @corpus
  #' The corpus with all nodes and articles
  #' 
  #' @references
  #' The list of all references ( references should be removed )
  #'
  #' @source
  #' The column name of the citing articles.
  #'
  #' @target
  #' The column name of the references that are cited.
  #' 
  #' @time_variable
  #' Variable that identify the year of publication
  #' 
  #' @time_window
  #' How much time should be covered by the network
  #' 
  #' @keep_singleton
  #' Do you want singleton in your network ?
  #' 
  #' @backbone_method
  #' fixedrow or sdsm
  #' 
  #' @significance_level
  #' keep edges that are significantly stronger or weaker than expected in the chosen null model to this level
  #' 
  
  require(data.table)
  require(backbone)
  require(magrittr)
  
  set.seed(6838)
  
  Nodes_coupling <- copy(corpus)
  Nodes_coupling[,c(source):=as.character(get(..source))]
  if(target %in% colnames(Nodes_coupling))
  {
    Nodes_coupling[,c(target):=as.character(get(target))]
  } else{
    print("You don't have a target column in your nodes table. Set 'compute_size' to FALSE")
  }
  Nodes_coupling[,c(time_variable):=as.character(get(time_variable))]
  
  Edges <- copy(references)
  Edges[,c(source):=as.character(get(source))]
  Edges[,c(target):=as.character(get(target))]
  Edges <- Edges[,.SD,.SDcols = c(source,target)]
  
  ######################### Dynamics networks **********************
  Nodes_coupling <- Nodes_coupling[order(get(time_variable))]
  
  # Find the time_window
  first_year <- Nodes_coupling[order(get(time_variable)), head(.SD, 1)][,get(time_variable)]
  last_year <- (as.numeric(Nodes_coupling[order(-get(time_variable)), head(.SD, 1)][,get(time_variable)]) - time_window +1) # +1 to get the very last year in the window
  all_years <- first_year:last_year
  
  # Bipartite network
  # ref_bipartite <- unique(Edges[get(source) %in% corpus[,get(source)],.SD,.SDcols = c(source,target)])
  
  # Prepare our list
  tbl_coup_list <- list()
  
  for (Year in all_years) {
    nodes_of_the_year <- Nodes_coupling[get(time_variable)>=Year & get(time_variable)<Year+time_window]
    
    ref_bipartite <- Edges[get(source) %in% nodes_of_the_year[,get(..source)]]
    ref_bipartite <- unique(ref_bipartite) %>% as.data.table()
    ref_bipartite[,Id_key:=as.character(get(source))]
    ref_bipartite[, c(target) := paste0(get(target),"_refs")]
    
    corpus_bipartite <- data.table(Id_key = unlist(ref_bipartite, use.names = FALSE))
    corpus_bipartite <- unique(corpus_bipartite) %>% as.data.table()
    corpus_bipartite[, type:=TRUE]
    corpus_bipartite[Id_key %in% ref_bipartite[,get(source)], type:=FALSE]
    
    bipartite_graph <- tbl_graph(nodes = corpus_bipartite, edges = ref_bipartite, directed = TRUE)
    id_tbl <- bipartite_graph %>% activate(nodes) %>% as.data.table()
    id_tbl[,name:=rownames(id_tbl)]
    id_tbl[,Source:=Id_key]
    id_tbl[,Target:=Id_key]
    id_tbl[,to:=as.integer(name)]
    id_tbl[,from:=as.integer(name)]
    # bipartite_graph <- bipartite_graph %>% activate(nodes) %>% mutate(types=type)
    matrix <- as.igraph(bipartite_graph)
    
    if(backbone_method=="fixedrow"){
      hyperg <- fixedrow(matrix, alpha = significance_level, class="igraph")}
    
    if(backbone_method=="sdsm"){
      hyperg <- sdsm(matrix, alpha = significance_level, class="igraph")
    }

    # hypergbb <- backbone.extract(hyperg, alpha = significance_level, class="igraph")
    # rm(hyperg)
    gc()
    network <- as_tbl_graph(hyperg, directed=FALSE)
    edges_backbone <- network %>% activate(edges) %>% as.data.table()
    edges_backbone <- edges_backbone %>% left_join(id_tbl[,.(from,Source)])
    edges_backbone <- edges_backbone %>% left_join(id_tbl[,.(to,Target)])
    edges_backbone[,from:=Source]
    edges_backbone[,to:=Target]

    if(compute_size==TRUE){
      # size of nodes
      nb_cit <- Edges[get(source) %in% nodes_of_the_year[,get(source)], .N, c(target)]
      colnames(nb_cit)[colnames(nb_cit) == "N"] <- "size"
      nodes_of_the_year <- merge(nodes_of_the_year, nb_cit, by = target, all.x = TRUE)
      nodes_of_the_year[is.na(size),size:=0]
    }

    # remove nodes with no edges
    if(keep_singleton==FALSE){
      nodes_of_the_year[,Source:=get(..source)]
      nodes_of_the_year <- nodes_of_the_year[Source %in% edges_backbone$Source | Source %in% edges_backbone$Target]
    }

    # make tbl
    tbl_coup_list[[as.character(Year)]] <- tbl_graph(nodes = nodes_of_the_year, edges = edges_backbone, directed = FALSE, node_key = source)
    print(Year)
  }

  return (tbl_coup_list)

}






























