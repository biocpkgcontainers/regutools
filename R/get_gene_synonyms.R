#' @title Retrieve gene synonyms
#' @description Given a list of genes (id, name, bnumber or gi),
#' get the gene synonyms (name, bnumber of gi).
#' @param regulondb A [regulondb()] object.
#' @param genes Character vector of gene identifiers (id, name, bnumber or gi).
#' @param from A `character()` specifying one of: id, name, bnumber of gi
#' @param to A `character()` specifying one or more of: id, name, bnumber of gi
#' @keywords geneid, bnumber, gi, synonyms
#' @author Jesús Emiliano Sotelo Fonseca
#' @return A [regulondb_result][regutools::regulondb_result-class] object.
#' @examples
#' ## Connect to the RegulonDB database if necessary
#' if (!exists("regulondb_conn")) regulondb_conn <- connect_database()
#'
#' ## Build the regulon db object
#' e_coli_regulondb <-
#'     regulondb(
#'         database_conn = regulondb_conn,
#'         organism = "E.coli",
#'         database_version = "1",
#'         genome_version = "1"
#'     )
#'
#' ## Lists all available identifiers for "araC"
#' get_gene_synonyms(e_coli_regulondb, "araC", from = "name")
#'
#' ## Retrieve only the ID
#' get_gene_synonyms(e_coli_regulondb, "araC", from = "name", to = "id")
#'
#' ## Use an ID to retrieve the synonyms
#' get_gene_synonyms(e_coli_regulondb, "ECK120000998", from = "id")
#' @export

get_gene_synonyms <-
    function(
      regulondb,
      genes,
      from = "name",
      to = c("id", "name", "bnumber", "gi")
    ) {
        # Function checks
        stopifnot(validObject(regulondb))

        if (length(from) > 1) {
            cli::cli_abort(c(
                "{.arg from} should be only one of {.val id}, {.val name},
                {.val bnumber}, or {.val gi}.",
                "x" = "You supplied {length(from)} values."
            ))
        }

        if (!is(genes, "character")) {
            cli::cli_abort(c(
                "{.arg genes} should be a character vector of gene
                identifiers.",
                "x" = "You supplied {.obj_type_friendly {genes}}."
            ))
        }

        if (!all(to %in% c("id", "name", "bnumber", "gi"))) {
            cli::cli_abort(c(
                "{.arg to} should be a character vector with one or more of
                {.val id}, {.val name}, {.val bnumber}, or {.val gi}.",
                "x" = "You supplied {.val {to}}."
            ))
        }

        if (!from %in% c("id", "name", "bnumber", "gi")) {
            cli::cli_abort(c(
                "{.arg from} should be one of {.val id}, {.val name},
                {.val bnumber}, or {.val gi}.",
                "x" = "You supplied {.val {from}}."
            ))
        }

        gene_filter <- list(genes)
        names(gene_filter) <- from

        # Convert GIs to gene names
        gene_synonyms <-
            get_dataset(
                regulondb,
                dataset = "GENE",
                attributes = to,
                filters = gene_filter
            )

        return(gene_synonyms)
    }
