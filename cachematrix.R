# These functions calculate and cache the inverse of a matrix
# to avoid unnecessary repeated computations.

# Creates a matrix object capable of caching its inverse.
makeCacheMatrix <- function(x = matrix()) {
    inverse <- NULL

    set <- function(y) {
        x <<- y
        inverse <<- NULL
    }

    get <- function() x

    setinverse <- function(value) {
        inverse <<- value
    }

    getinverse <- function() inverse

    list(set = set,
         get = get,
         setinverse = setinverse,
         getinverse = getinverse)
}

# Returns the cached inverse if available.
# Otherwise, calculates and caches the inverse.
cacheSolve <- function(x, ...) {
    inverse <- x$getinverse()

    if (!is.null(inverse)) {
        message("getting cached data")
        return(inverse)
    }

    data <- x$get()
    inverse <- solve(data, ...)
    x$setinverse(inverse)

    return(inverse)
}
