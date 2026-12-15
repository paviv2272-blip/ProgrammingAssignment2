
## Create a special matrix that can cache its inverse

makeCacheMatrix <- function(x = matrix()) {
  m <- NULL

  set <- function(y) {
    x <<- y
    m <<- NULL
  }

  get <- function() x

  setsolve <- function(solve) {
    m <<- solve
  }

  getsolve <- function() m

  list(set = set,
       get = get,
       setsolve = setsolve,
       getsolve = getsolve)
}

## Calculate the inverse of the matrix

cacheSolve <- function(x, ...) {
  m <- x$getsolve()

  if (!is.null(m)) {
    message("Getting cached data")
    return(m)
  }

  data <- x$get()

  m <- solve(data, ...)

  x$setsolve(m)

  m
}
