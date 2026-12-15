## Creates a special "matrix" object that can cache its inverse.
makeCacheMatrix <- function(x = matrix()) 
  {
  inv <- NULL # Initialize the cached inverse to NULL in this function's environment 
  set <- function(y) {
    x <<- y # Update 'x' in the parent (enclosing) environment with new matrix 'y'
  inv <<- NULL # Reset cached 'inv' to NULL because the matrix has changed 
  }
  get <- function() x # Return the stored matrix 'x' from the enclosing environment
  setinverse <- function(inverse)
    inv <<- inverse # Save computed inverse into 'inv' in enclosing environment
  getinverse <- function() 
    inv # Retrieve the cached inverse 'inv' (or NULL if not yet cached) 
  # Return a named list of the four closures so they can be called via x$set(), x$get(), etc.
  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}
  
  
  ## Computes the inverse of the special "matrix" returned by makeCacheMatrix.
  ## Retrieves the cached inverse if already calculated and the matrix is unchanged.
  
  cacheSolve <- function(x, ...)
  { 
    inv <- x$getinverse() # Check if an inverse is already stored in the cache
    if(!is.null(inv)) { # If 'inv' is not NULL (cache hit)
      message("getting cached data") # Notify that cached data is being used 
      return(inv) # Return the cached inverse immediately and exit cacheSolve
    }
    data <- x$get() # Cache miss: fetch the original matrix from 'x' 
    inv <- solve(data, ...) # Compute the matrix inverse (forwarding any extra args via '...') 
    x$setinverse(inv) # Store the newly computed inverse in 'x' for future calls 
    inv # Return the computed inverse
    }
