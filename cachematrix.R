## These functions create a special matrix object that can cache its inverse
## and compute/retrieve that cached inverse using lexical scoping.

## Write a short comment describing this function:
## makeCacheMatrix creates a special list-like object that stores a matrix
## and its cached inverse, with setters/getters for both.

makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL
        set <- function(y) {
                x <<- y
                inv <<- NULL
        }
        get <- function() x
        setInverse <- function(inverse) inv <<- inverse
        getInverse <- function() inv
        list(set = set, get = get, setInverse = setInverse, getInverse = getInverse)
}

## Write a short comment describing this function:
## cacheSolve returns the inverse of the matrix stored in the special object
## created by makeCacheMatrix. If the inverse has already been computed and
## the matrix has not changed, it retrieves the cached value.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
        inv <- x$getInverse()
        if (!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        mat <- x$get()
        inv <- solve(mat, ...)
        x$setInverse(inv)
        inv
}
