# rlication

    Code
      r
    Message
      Ambiorix router  8 routes, 0 middleware
      /users
      |- GET      /users
      |- POST     /users
      |- PUT      /users
      |- PATCH    /users
      |- DELETE   /users
      |- ALL      /users
      |- OPTIONS  /users
      |- GET      /users/.path
      \- receive  message

# an app prints as a tree of its routers, routes and middleware

    Code
      app
    Message
      Ambiorix web server  4 routes, 3 middleware
      /
      |- use      limit
      |- use      auth
      |- static   /static                   > assets/
      |- ALL      /
      |- receive  hello
      |- router   /users
      |  |- use      auth
      |  |- param    :id
      |  |- GET      /users/:id             docs
      |  |- POST     /users                 [limit]  error handler
      |  \- router   /users/posts
      |     \- DELETE   /users/posts/:post  [auth, limit]
      \- router   /empty                    no routes

---

    Code
      users
    Message
      Ambiorix router  3 routes, 1 middleware
      /users
      |- use      auth
      |- param    :id
      |- GET      /users/:id             docs
      |- POST     /users                 [limit]  error handler
      \- router   /users/posts
         \- DELETE   /users/posts/:post  [auth, limit]

---

    Code
      posts
    Message
      Ambiorix router  1 route, 0 middleware
      /posts
      \- DELETE   /posts/:post  [auth, limit]

