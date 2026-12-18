## Matrix Inverse Caching to optimize performance
## makeCacheMatrix creates a matrix object with caching capabilities.
## cacheSolve computes the inverse of a matrix, caching the result for future use.

## Creates an object that stores a matrix and its inverse matrix
## It provides functions to set and retrieve the matrix,
## as well as to set and retrieve the inverse matrix.

makeCacheMatrix <- function(x = matrix()) {
  i <- NULL
  set <- function(y) {
    x <<- y
    i <<- NULL
  }
  get <- function() x
  setinverse <- function(inv) i <<- inv
  getinverse <- function() i
  list(set = set, get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## Computes the inverse matrix of a given matrix and stores it in the cache.
## If the inverse matrix is already in the cache, it is directly returned.

cacheSolve <- function(x, ...) {
  ## Return a matrix that is the inverse of 'x'
  i <- x$getinverse()
  if(!is.null(i)) {
    message("getting cached data")
    return(i)
  }
  data <- x$get()
  i <- solve(data, ...) 
  x$setinverse(i)
  i
}
