// The to-do REST service by hand with net/http and encoding/json: the same routes, checks and
// answers as Services.HttpJsonApi, a mutex around a map, and a middleware counting requests.
package main

import (
	"encoding/json"
	"fmt"
	"log"
	"net/http"
	"os"
	"slices"
	"strconv"
	"strings"
	"sync"
	"sync/atomic"
	"unicode/utf8"
)

type Item struct {
	ID       int      `json:"id"`
	Title    string   `json:"title"`
	Tags     []string `json:"tags"`
	Priority int      `json:"priority"`
	Done     bool     `json:"done"`
}

type page struct {
	Items []Item `json:"items"`
	Total int    `json:"total"`
}

type problem struct {
	Error string `json:"error"`
}

type store struct {
	mutex  sync.RWMutex
	nextID int
	items  map[int]Item
}

var requests atomic.Int64

func main() {
	port := "8092"
	if len(os.Args) > 1 {
		port = os.Args[1]
	}
	todo := &store{nextID: 1, items: map[int]Item{}}
	mux := http.NewServeMux()
	mux.Handle("POST /items", counted(todo.createItem))
	mux.Handle("GET /items/{id}", counted(todo.getItem))
	mux.Handle("GET /items", counted(todo.listItems))
	mux.Handle("PUT /items/{id}", counted(todo.updateItem))
	mux.Handle("GET /stats", counted(stats))
	fmt.Println("http-json-api on " + port)
	log.Fatal(http.ListenAndServe("127.0.0.1:"+port, mux))
}

// counted is the middleware: every request bumps the counter on the way in.
func counted(next http.HandlerFunc) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		requests.Add(1)
		next(w, r)
	})
}

type details struct {
	Title    *string   `json:"title"`
	Tags     *[]string `json:"tags"`
	Priority *int      `json:"priority"`
	Done     *bool     `json:"done"`
}

func (todo *store) createItem(w http.ResponseWriter, r *http.Request) {
	var body details
	if err := json.NewDecoder(r.Body).Decode(&body); err != nil || body.Title == nil || body.Tags == nil || body.Priority == nil {
		writeJSON(w, http.StatusBadRequest, problem{"Invalid request"})
		return
	}
	item, err := validItem(*body.Title, *body.Tags, *body.Priority)
	if err != nil {
		writeJSON(w, http.StatusBadRequest, problem{err.Error()})
		return
	}
	todo.mutex.Lock()
	item.ID = todo.nextID
	todo.nextID++
	todo.items[item.ID] = item
	todo.mutex.Unlock()
	writeJSON(w, http.StatusCreated, item)
}

func (todo *store) getItem(w http.ResponseWriter, r *http.Request) {
	id, err := strconv.Atoi(r.PathValue("id"))
	if err != nil {
		writeJSON(w, http.StatusBadRequest, problem{"Invalid request"})
		return
	}
	todo.mutex.RLock()
	item, found := todo.items[id]
	todo.mutex.RUnlock()
	if !found {
		writeJSON(w, http.StatusNotFound, problem{fmt.Sprintf("no item %d", id)})
		return
	}
	writeJSON(w, http.StatusOK, item)
}

func (todo *store) listItems(w http.ResponseWriter, r *http.Request) {
	query := r.URL.Query()
	tag, hasTag := query.Get("tag"), query.Has("tag")
	done, hasDone := query.Get("done"), query.Has("done")
	offset := max(0, intOr(query.Get("offset"), 0))
	limit := min(100, max(1, intOr(query.Get("limit"), 20)))
	todo.mutex.RLock()
	matching := make([]Item, 0, len(todo.items))
	for _, item := range todo.items {
		if (!hasTag || slices.Contains(item.Tags, tag)) && (!hasDone || done == strconv.FormatBool(item.Done)) {
			matching = append(matching, item)
		}
	}
	todo.mutex.RUnlock()
	slices.SortFunc(matching, func(a, b Item) int { return a.ID - b.ID })
	from := min(offset, len(matching))
	to := min(offset+limit, len(matching))
	writeJSON(w, http.StatusOK, page{Items: matching[from:to], Total: len(matching)})
}

func (todo *store) updateItem(w http.ResponseWriter, r *http.Request) {
	id, err := strconv.Atoi(r.PathValue("id"))
	if err != nil {
		writeJSON(w, http.StatusBadRequest, problem{"Invalid request"})
		return
	}
	var body details
	if err := json.NewDecoder(r.Body).Decode(&body); err != nil || body.Title == nil || body.Tags == nil || body.Priority == nil || body.Done == nil {
		writeJSON(w, http.StatusBadRequest, problem{"Invalid request"})
		return
	}
	item, err := validItem(*body.Title, *body.Tags, *body.Priority)
	if err != nil {
		writeJSON(w, http.StatusBadRequest, problem{err.Error()})
		return
	}
	item.ID, item.Done = id, *body.Done
	todo.mutex.Lock()
	_, found := todo.items[id]
	if found {
		todo.items[id] = item
	}
	todo.mutex.Unlock()
	if !found {
		writeJSON(w, http.StatusNotFound, problem{fmt.Sprintf("no item %d", id)})
		return
	}
	writeJSON(w, http.StatusOK, item)
}

func stats(w http.ResponseWriter, r *http.Request) {
	writeJSON(w, http.StatusOK, struct {
		Requests int64 `json:"requests"`
	}{requests.Load()})
}

func validItem(title string, tags []string, priority int) (Item, error) {
	title = strings.TrimSpace(title)
	switch {
	case title == "":
		return Item{}, fmt.Errorf("title is required")
	case utf8.RuneCountInString(title) > 100:
		return Item{}, fmt.Errorf("title is longer than 100 characters")
	case len(tags) > 10:
		return Item{}, fmt.Errorf("at most 10 tags")
	case slices.Contains(tags, ""):
		return Item{}, fmt.Errorf("tags can't be empty")
	case priority < 1 || priority > 5:
		return Item{}, fmt.Errorf("priority must be between 1 and 5, got %d", priority)
	}
	return Item{Title: title, Tags: tags, Priority: priority}, nil
}

func intOr(text string, fallback int) int {
	if number, err := strconv.Atoi(text); err == nil {
		return number
	}
	return fallback
}

func writeJSON(w http.ResponseWriter, status int, value any) {
	body, err := json.Marshal(value)
	if err != nil {
		http.Error(w, err.Error(), http.StatusInternalServerError)
		return
	}
	w.Header().Set("Content-Type", "application/json; charset=utf-8")
	w.WriteHeader(status)
	w.Write(body)
}
