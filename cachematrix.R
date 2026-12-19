## Put comments here that give an overall description of what your
## functions do

## This function creates a special "matrix" object that can cache its inverse.
makeCacheMatrix <- function(x = matrix()) {
    inv <- NULL
    
    # Set the value of the matrix and clear any previously cached inverse
    set <- function(y) {
        x <<- y
        inv <<- NULL
    }
    
    # Get the value of the matrix
    get <- function() x
    
    # Set the value of the inverse in the cache
    setinverse <- function(inverse) inv <<- inverse
    
    # Get the value of the inverse from the cache
    getinverse <- function() inv
    
    # Return a list containing the four functions
    list(set = set, get = get,
         setinverse = setinverse,
         getinverse = getinverse)
}


## This function computes the inverse of the special "matrix" returned by
## makeCacheMatrix above. If the inverse has already been calculated (and the
## matrix has not changed), then cacheSolve retrieves the inverse from the cache.
cacheSolve <- function(x, ...) {
    # Check if the inverse is already cached
    inv <- x$getinverse()
    if(!is.null(inv)) {
        message("getting cached data")
        return(inv)
    }
    
    # Otherwise, compute the inverse
    data <- x$get()
    inv <- solve(data, ...)
    
    # Cache the computed inverse
    x$setinverse(inv)
    
    # Return the inverse
    inv
}
