## When you define a matrix, call the function "makeCacheMatrix" and assign its result
## in a new variable. Then if you want to calculate the inverse of that matrix, call
## the function "cacheSolve" using the new variable. If you want the inverse again you
## can use the same function but it won't be recalculated but it retrieved from cache

## This function basically sets and gets both the value of the matrix and its inverse

makeCacheMatrix <- function(x = matrix()) {
  i <- NULL
  set <- function(y) {
    x <<- y
    i <<- NULL
  }
  get <- function() x
  setinverse <- function(solve) i <<- solve
  getinverse <- function() i
  list(set = set, get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## This function mainly checks if the inverse of a specific matrix already has been
## calculated or if not, it computes the inverse and set the value of it in cache for
## later retrieval 

cacheSolve <- function(x, ...) {
  i <- x$getinverse()
  if (!is.null(i)) {
    message('Retrieving cached inverse')
    return(i)
  }
  Mat <- x$get()
  i <- solve(Mat,)
  x$setinverse(i)
  i
}
