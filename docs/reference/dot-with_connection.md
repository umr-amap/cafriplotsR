# Run a function on a connection, checked out when a pool is given

Run a function on a connection, checked out when a pool is given

## Usage

``` r
.with_connection(con, f)
```

## Arguments

- con:

  Connection or pool.

- f:

  Function of one argument, the connection.

## Value

The value of `f`.
