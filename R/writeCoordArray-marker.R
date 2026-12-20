### Nothing in this file is exported.
#
# The in-progress marker of a coordinate-array write. A write of an array can take
# long (and a killed one leaves some of the files of a grid and not the others), so
# the directory carries '_INCOMPLETE' from before the first file is written until
# the last one is: a reader that finds it refuses the directory, as it does for a
# streamed resource. The marker is made together with the directory and is removed
# when the write returns. A write that is killed leaves it. So does a write that
# fails after it has written a file; one that fails before it wrote any (a slab
# whose values the type of the dataset cannot hold is refused so) leaves the
# directory as it was, marker and all.

.COORD_MARKER <- "_INCOMPLETE"

.isRemotePath <- function(path) grepl("^[A-Za-z][A-Za-z0-9+.-]*://", path)

# Take the directory of a write and mark it in progress. Returns the path of the
# marker (NULL for a remote path, which cannot be marked this way). A write that
# is not an append goes into a new or empty directory; an append goes into a
# directory that is not marked, since a marker there means the write before did not
# finish and what is in it is not a whole array to append to.
.claimCoordPath <- function(path, append = FALSE) {
    if (.isRemotePath(path)) {
        return(NULL)
    }
    marker <- file.path(path, .COORD_MARKER)
    if (dir.exists(path)) {
        entries <- list.files(path, all.files = TRUE, no.. = TRUE)
        if (.COORD_MARKER %in% entries) {
            stop("'", path, "' is marked incomplete: '", .COORD_MARKER, "' is in it, so an ",
                 "earlier write of it did not finish. Remove the directory and write ",
                 "it again.", call. = FALSE)
        }
        if (!append && length(entries)) {
            stop("'", path, "' already exists and is not empty. An array is written ",
                 "into a new or empty directory; remove the directory to write it ",
                 "again, or use 'append = TRUE' to add to it.", call. = FALSE)
        }
    } else if (!append) {
        dir.create(path, recursive = TRUE, showWarnings = FALSE)
        if (!dir.exists(path)) {
            stop("could not create '", path, "'", call. = FALSE)
        }
    }
    if (!dir.exists(path)) {
        return(NULL)
    }
    before <- list.files(path, all.files = TRUE, recursive = TRUE)
    if (!file.create(marker)) {
        stop("could not create the in-progress marker in '", path, "'", call. = FALSE)
    }
    list(marker = marker, path = path, before = before)
}

# The write has returned: the directory is whole
.releaseCoordPath <- function(claim) {
    if (!is.null(claim)) {
        unlink(path.expand(claim[["marker"]]), expand = FALSE)
    }
    invisible(NULL)
}

# The write failed. If it wrote nothing, the directory is as it was before the
# write, marker included; if it wrote a file, what is there is part of an array
# and the marker stays.
.abandonCoordPath <- function(claim) {
    if (is.null(claim) || !file.exists(claim[["marker"]])) {
        return(invisible(NULL))
    }
    now <- setdiff(list.files(claim[["path"]], all.files = TRUE, recursive = TRUE), .COORD_MARKER)
    if (setequal(now, claim[["before"]])) {
        unlink(path.expand(claim[["marker"]]), expand = FALSE)
    }
    invisible(NULL)
}

# COPY ... PARTITION_BY refuses a directory that holds a file, and the marker is
# one. The directory was empty before the marker (see .claimCoordPath()), so the
# files that the copy writes cannot replace any, and the option says so.
.copyIntoMarkedDir <- function(sql) {
    sub("\\)$", ", OVERWRITE_OR_IGNORE true)", sql)
}
