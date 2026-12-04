package main

import (
	"net/http"
	"os"
	"runtime"
	"strconv"

	"github.com/gin-gonic/gin"
)

func main() {
	gin.SetMode(gin.ReleaseMode)
	runtime.GOMAXPROCS(4)

	r := gin.New()
	r.GET("/plaintext", func(c *gin.Context) {
		c.String(http.StatusOK, "Hello, World!")
	})
	r.GET("/json", func(c *gin.Context) {
		c.JSON(http.StatusOK, gin.H{"message": "Hello, World!", "id": 42, "ok": true})
	})
	r.GET("/users/:id", func(c *gin.Context) {
		id, _ := strconv.ParseUint(c.Param("id"), 10, 64)
		c.JSON(http.StatusOK, gin.H{"id": id, "name": "user-" + c.Param("id"), "ok": true})
	})

	port := os.Getenv("PORT")
	if port == "" {
		port = "8080"
	}
	if err := r.Run("127.0.0.1:" + port); err != nil {
		panic(err)
	}
}
