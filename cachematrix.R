
## Functions to cache the inverse of a matrix

## Creates a special matrix object that can store its inverse
makeCacheMatrix <- function(x = matrix()) {

  m <- NULL

  set <- function(y) {
    x <<- y
    m <<- NULL
  }

  get <- function() {
    x
  }

  setsolve <- function(solve) {
    m <<- solve
  }

  getsolve <- function() {
    m
  }

  list(
    set = set,
    get = get,
    setsolve = setsolve,
    getsolve = getsolve
  )
}


## Calculates the inverse of a matrix or retrieves it from cache
cacheSolve <- function(x, ...) {

  m <- x$getsolve()

  if (!is.null(m)) {
    message("getting cached data")
    return(m)
  }

  data <- x$get()

  m <- solve(data, ...)

  x$setsolve(m)

  m
}
