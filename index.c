/* ============================================================================
 * UniSync - Centralized University Information & Academic Task Manager
 * ----------------------------------------------------------------------------
 * Scope (approved):
 *   - Add, update and manage academic tasks
 *   - Set deadlines and track task completion
 *   - Manage university events
 *   - Publish and search announcements
 *   - Display upcoming events and deadlines
 *   - Generate summaries of pending tasks
 * Bonus (innovation):
 *   - Smart Inbox Scanner: reads email text, detects assignments, events,
 *     notices and class cancellations, extracts dates/times, and creates
 *     tasks / events / announcements automatically.
 *
 * Data is stored in plain text files (tasks.txt, events.txt,
 * announcements.txt) in the folder where the program runs.
 *
 * Compile:  gcc unisync.c -o unisync
 * Run:      ./unisync
 * ========================================================================== */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <time.h>

/* ============================ 1. CONSTANTS & TYPES ======================== */

#define TITLE_LEN 100
#define SHORT_LEN 50
#define TEXT_LEN  300
#define MAX_TOK   300

#define TASK_FILE "tasks.txt"
#define EVENT_FILE "events.txt"
#define ANN_FILE  "announcements.txt"

typedef struct { int d, m, y; } Date;

typedef struct {
    int  id;
    char title[TITLE_LEN];
    char course[SHORT_LEN];
    Date due;
    int  priority;              /* 1 = High, 2 = Medium, 3 = Low */
    int  done;                  /* 0 = pending, 1 = completed    */
} Task;

typedef struct {
    int  id;
    char title[TITLE_LEN];
    char location[SHORT_LEN];
    Date date;
    char time[16];
} Event;

typedef struct {
    int  id;
    char title[TITLE_LEN];
    char category[SHORT_LEN];
    char body[TEXT_LEN];
    Date posted;
} Announcement;

typedef enum { KIND_TASK, KIND_EVENT, KIND_NOTICE, KIND_CANCEL } Kind;

static const char *CATEGORIES[] = { "General", "Academic", "Registration",
                                    "Exam", "Class Update", "Event" };
#define NUM_CATEGORIES 6

/* Dynamic arrays (grow with realloc) */
static Task         *tasks = NULL;  static int ntasks = 0,  ctasks = 0,  next_task_id = 1;
static Event        *events = NULL; static int nevents = 0, cevents = 0, next_event_id = 1;
static Announcement *anns = NULL;   static int nanns = 0,   canns = 0,   next_ann_id = 1;

#define GROW(arr, cnt, cap, T)                                              \
    do {                                                                    \
        if ((cnt) >= (cap)) {                                               \
            (cap) = (cap) ? (cap) * 2 : 8;                                  \
            T *tmp_ = realloc((arr), (size_t)(cap) * sizeof(T));            \
            if (!tmp_) { puts("Out of memory."); exit(1); }                 \
            (arr) = tmp_;                                                   \
        }                                                                   \
    } while (0)

/* ============================ 2. INPUT HELPERS ============================ */

static void finish_on_eof(void) {
    puts("\n\nInput closed. All data is saved. Goodbye!");
    exit(0);
}

static void trim(char *s) {
    size_t n = strlen(s);
    while (n > 0 && isspace((unsigned char)s[n - 1])) s[--n] = '\0';
    size_t i = 0;
    while (s[i] && isspace((unsigned char)s[i])) i++;
    if (i) memmove(s, s + i, strlen(s + i) + 1);
}

/* '|' is our file separator, so it must never appear inside a field */
static void sanitize(char *s) {
    for (; *s; s++)
        if (*s == '|' || *s == '\n' || *s == '\r') *s = '/';
}

static void read_line(const char *prompt, char *buf, size_t size) {
    printf("%s", prompt);
    fflush(stdout);
    if (!fgets(buf, (int)size, stdin)) finish_on_eof();
    buf[strcspn(buf, "\r\n")] = '\0';
    sanitize(buf);
    trim(buf);
}

static void read_required(const char *prompt, char *buf, size_t size) {
    do {
        read_line(prompt, buf, size);
        if (!buf[0]) puts("  This field cannot be empty.");
    } while (!buf[0]);
}

static int read_int(const char *prompt, int lo, int hi) {
    char buf[32];
    for (;;) {
        read_line(prompt, buf, sizeof buf);
        char *end;
        long v = strtol(buf, &end, 10);
        if (buf[0] && *end == '\0' && v >= lo && v <= hi) return (int)v;
        printf("  Please enter a number between %d and %d.\n", lo, hi);
    }
}

static int confirm(const char *prompt) {
    char buf[16];
    read_line(prompt, buf, sizeof buf);
    return tolower((unsigned char)buf[0]) == 'y';
}

static int contains_ci(const char *hay, const char *needle) {
    size_t nl = strlen(needle);
    if (!nl) return 1;
    for (; *hay; hay++) {
        size_t i = 0;
        while (i < nl && hay[i] &&
               tolower((unsigned char)hay[i]) == tolower((unsigned char)needle[i]))
            i++;
        if (i == nl) return 1;
    }
    return 0;
}

static int eq_ci(const char *a, const char *b) {
    while (*a && *b) {
        if (tolower((unsigned char)*a) != tolower((unsigned char)*b)) return 0;
        a++; b++;
    }
    return *a == *b;
}

static void print_header(const char *title) {
    printf("\n================ %s ================\n", title);
}

/* ============================ 3. DATE HELPERS ============================= */

static int is_leap(int y) { return (y % 4 == 0 && y % 100 != 0) || y % 400 == 0; }

static int days_in_month(int m, int y) {
    static const int dm[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
    return (m == 2 && is_leap(y)) ? 29 : dm[m - 1];
}

static int date_valid(Date d) {
    return d.y >= 2000 && d.y <= 2100 && d.m >= 1 && d.m <= 12 &&
           d.d >= 1 && d.d <= days_in_month(d.m, d.y);
}

static int date_cmp(Date a, Date b) {
    if (a.y != b.y) return a.y - b.y;
    if (a.m != b.m) return a.m - b.m;
    return a.d - b.d;
}

static Date today_date(void) {
    time_t now = time(NULL);
    struct tm *t = localtime(&now);
    Date d = { t->tm_mday, t->tm_mon + 1, t->tm_year + 1900 };
    return d;
}

static time_t date_to_time(Date d) {
    struct tm t;
    memset(&t, 0, sizeof t);
    t.tm_mday = d.d;
    t.tm_mon = d.m - 1;
    t.tm_year = d.y - 1900;
    t.tm_hour = 12;             /* noon avoids daylight-saving edge cases */
    t.tm_isdst = -1;
    return mktime(&t);
}

/* Number of days from 'from' to 'to' (negative if 'to' is in the past) */
static int days_between(Date from, Date to) {
    double diff = difftime(date_to_time(to), date_to_time(from)) / 86400.0;
    return (int)(diff < 0 ? diff - 0.5 : diff + 0.5);
}

static void date_str(Date d, char *out, size_t n) {
    snprintf(out, n, "%02d-%02d-%04d", d.d, d.m, d.y);
}

static void relative_label(Date d, char *out, size_t n) {
    int diff = days_between(today_date(), d);
    if (diff < 0)       snprintf(out, n, "OVERDUE %dd", -diff);
    else if (diff == 0) snprintf(out, n, "TODAY");
    else if (diff == 1) snprintf(out, n, "Tomorrow");
    else                snprintf(out, n, "in %d days", diff);
}

static int parse_date_str(const char *s, Date *out) {
    Date d;
    char s1, s2;
    if (sscanf(s, "%d%c%d%c%d", &d.d, &s1, &d.m, &s2, &d.y) == 5 &&
        (s1 == '-' || s1 == '/') && (s2 == '-' || s2 == '/') && date_valid(d)) {
        *out = d;
        return 1;
    }
    return 0;
}

/* Returns 1 if a date was entered, 0 if left blank (only when allow_blank) */
static int read_date(const char *prompt, Date *out, int allow_blank) {
    char buf[32];
    for (;;) {
        read_line(prompt, buf, sizeof buf);
        if (!buf[0] && allow_blank) return 0;
        if (parse_date_str(buf, out)) return 1;
        puts("  Invalid date. Use DD-MM-YYYY (example: 02-12-2026).");
    }
}

/* ============================ 4. FILE STORAGE ============================= */

/* Splits 'line' on '|' in place; returns the number of fields found */
static int split(char *line, char *f[], int max) {
    int n = 0;
    f[n++] = line;
    for (char *p = line; *p && n < max; p++)
        if (*p == '|') { *p = '\0'; f[n++] = p + 1; }
    return n;
}

static int cmp_task_due(const void *a, const void *b) {
    const Task *x = a, *y = b;
    int c = date_cmp(x->due, y->due);
    return c ? c : x->priority - y->priority;
}
static int cmp_event_date(const void *a, const void *b) {
    return date_cmp(((const Event *)a)->date, ((const Event *)b)->date);
}
static void sort_tasks(void)  { if (ntasks > 1)  qsort(tasks,  (size_t)ntasks,  sizeof(Task),  cmp_task_due); }
static void sort_events(void) { if (nevents > 1) qsort(events, (size_t)nevents, sizeof(Event), cmp_event_date); }

static void save_tasks(void) {
    FILE *f = fopen(TASK_FILE, "w");
    if (!f) { puts("Warning: could not save tasks."); return; }
    for (int i = 0; i < ntasks; i++) {
        Task *t = &tasks[i];
        fprintf(f, "%d|%s|%s|%d|%d|%d|%d|%d\n", t->id, t->title, t->course,
                t->due.d, t->due.m, t->due.y, t->priority, t->done);
    }
    fclose(f);
}

static void save_events(void) {
    FILE *f = fopen(EVENT_FILE, "w");
    if (!f) { puts("Warning: could not save events."); return; }
    for (int i = 0; i < nevents; i++) {
        Event *e = &events[i];
        fprintf(f, "%d|%s|%s|%d|%d|%d|%s\n", e->id, e->title, e->location,
                e->date.d, e->date.m, e->date.y, e->time);
    }
    fclose(f);
}

static void save_anns(void) {
    FILE *f = fopen(ANN_FILE, "w");
    if (!f) { puts("Warning: could not save announcements."); return; }
    for (int i = 0; i < nanns; i++) {
        Announcement *a = &anns[i];
        fprintf(f, "%d|%s|%s|%d|%d|%d|%s\n", a->id, a->title, a->category,
                a->posted.d, a->posted.m, a->posted.y, a->body);
    }
    fclose(f);
}

static void load_tasks(void) {
    FILE *f = fopen(TASK_FILE, "r");
    if (!f) return;
    char line[1024], *fld[8];
    while (fgets(line, sizeof line, f)) {
        line[strcspn(line, "\r\n")] = '\0';
        if (split(line, fld, 8) < 8) continue;
        Task t;
        memset(&t, 0, sizeof t);
        t.id = atoi(fld[0]);
        snprintf(t.title, sizeof t.title, "%s", fld[1]);
        snprintf(t.course, sizeof t.course, "%s", fld[2]);
        t.due.d = atoi(fld[3]); t.due.m = atoi(fld[4]); t.due.y = atoi(fld[5]);
        t.priority = atoi(fld[6]);
        t.done = atoi(fld[7]);
        if (!date_valid(t.due)) continue;
        GROW(tasks, ntasks, ctasks, Task);
        tasks[ntasks++] = t;
        if (t.id >= next_task_id) next_task_id = t.id + 1;
    }
    fclose(f);
    sort_tasks();
}

static void load_events(void) {
    FILE *f = fopen(EVENT_FILE, "r");
    if (!f) return;
    char line[1024], *fld[7];
    while (fgets(line, sizeof line, f)) {
        line[strcspn(line, "\r\n")] = '\0';
        if (split(line, fld, 7) < 7) continue;
        Event e;
        memset(&e, 0, sizeof e);
        e.id = atoi(fld[0]);
        snprintf(e.title, sizeof e.title, "%s", fld[1]);
        snprintf(e.location, sizeof e.location, "%s", fld[2]);
        e.date.d = atoi(fld[3]); e.date.m = atoi(fld[4]); e.date.y = atoi(fld[5]);
        snprintf(e.time, sizeof e.time, "%s", fld[6]);
        if (!date_valid(e.date)) continue;
        GROW(events, nevents, cevents, Event);
        events[nevents++] = e;
        if (e.id >= next_event_id) next_event_id = e.id + 1;
    }
    fclose(f);
    sort_events();
}

static void load_anns(void) {
    FILE *f = fopen(ANN_FILE, "r");
    if (!f) return;
    char line[1024], *fld[7];
    while (fgets(line, sizeof line, f)) {
        line[strcspn(line, "\r\n")] = '\0';
        if (split(line, fld, 7) < 7) continue;
        Announcement a;
        memset(&a, 0, sizeof a);
        a.id = atoi(fld[0]);
        snprintf(a.title, sizeof a.title, "%s", fld[1]);
        snprintf(a.category, sizeof a.category, "%s", fld[2]);
        a.posted.d = atoi(fld[3]); a.posted.m = atoi(fld[4]); a.posted.y = atoi(fld[5]);
        snprintf(a.body, sizeof a.body, "%s", fld[6]);
        if (!date_valid(a.posted)) continue;
        GROW(anns, nanns, canns, Announcement);
        anns[nanns++] = a;
        if (a.id >= next_ann_id) next_ann_id = a.id + 1;
    }
    fclose(f);
}

/* ============================ 5. ACADEMIC TASKS =========================== */

static const char *prio_name(int p) { return p == 1 ? "High" : p == 2 ? "Medium" : "Low"; }

static int find_task(int id) {
    for (int i = 0; i < ntasks; i++) if (tasks[i].id == id) return i;
    return -1;
}

static int create_task(const char *title, const char *course, Date due, int prio) {
    Task t;
    memset(&t, 0, sizeof t);
    t.id = next_task_id++;
    snprintf(t.title, sizeof t.title, "%s", title);
    snprintf(t.course, sizeof t.course, "%s", course);
    t.due = due;
    t.priority = prio;
    GROW(tasks, ntasks, ctasks, Task);
    tasks[ntasks++] = t;
    sort_tasks();
    save_tasks();
    return t.id;
}

static void print_task_header(void) {
    printf("\n %-4s %-4s %-34s %-12s %-11s %-7s %s\n",
           "ID", "Done", "Title", "Course", "Due", "Prio", "Status");
    puts(" ---------------------------------------------------------------------------------------");
}

static void print_task_row(const Task *t) {
    char ds[16], lab[24];
    date_str(t->due, ds, sizeof ds);
    if (t->done) snprintf(lab, sizeof lab, "Completed");
    else relative_label(t->due, lab, sizeof lab);
    printf(" %-4d %-4s %-34.34s %-12.12s %-11s %-7s %s\n", t->id,
           t->done ? "[x]" : "[ ]", t->title, t->course, ds, prio_name(t->priority), lab);
}

/* filter: 0 = all, 1 = pending, 2 = completed. kw: optional search keyword */
static void list_tasks(int filter, const char *kw) {
    int shown = 0;
    for (int i = 0; i < ntasks; i++) {
        Task *t = &tasks[i];
        if (filter == 1 && t->done) continue;
        if (filter == 2 && !t->done) continue;
        if (kw && kw[0] && !contains_ci(t->title, kw) && !contains_ci(t->course, kw)) continue;
        if (!shown) print_task_header();
        print_task_row(t);
        shown++;
    }
    if (!shown) puts("\n  No tasks to show.");
    else printf("\n  %d task(s) shown.\n", shown);
}

static void add_task(void) {
    char title[TITLE_LEN], course[SHORT_LEN];
    Date due;
    print_header("ADD TASK");
    read_required("Title: ", title, sizeof title);
    read_line("Course (optional): ", course, sizeof course);
    if (!course[0]) snprintf(course, sizeof course, "General");
    read_date("Deadline (DD-MM-YYYY): ", &due, 0);
    puts("Priority: 1 = High, 2 = Medium, 3 = Low");
    int prio = read_int("Priority: ", 1, 3);
    int id = create_task(title, course, due, prio);
    printf("Task #%d added.\n", id);
}

static void update_task(void) {
    list_tasks(0, NULL);
    if (!ntasks) return;
    int id = read_int("\nTask ID to update (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_task(id);
    if (i < 0) { puts("Task not found."); return; }
    Task *t = &tasks[i];
    char buf[TEXT_LEN];
    Date d;
    puts("Leave a field blank to keep its current value.");
    read_line("New title: ", buf, sizeof buf);
    if (buf[0]) snprintf(t->title, sizeof t->title, "%.*s", TITLE_LEN - 1, buf);
    read_line("New course: ", buf, sizeof buf);
    if (buf[0]) snprintf(t->course, sizeof t->course, "%.*s", SHORT_LEN - 1, buf);
    if (read_date("New deadline (DD-MM-YYYY): ", &d, 1)) t->due = d;
    read_line("New priority (1-3): ", buf, sizeof buf);
    if (buf[0]) {
        int p = atoi(buf);
        if (p >= 1 && p <= 3) t->priority = p;
        else puts("Priority unchanged (must be 1-3).");
    }
    sort_tasks();
    save_tasks();
    puts("Task updated.");
}

static void toggle_task(void) {
    list_tasks(0, NULL);
    if (!ntasks) return;
    int id = read_int("\nTask ID to mark complete / undo (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_task(id);
    if (i < 0) { puts("Task not found."); return; }
    tasks[i].done = !tasks[i].done;
    save_tasks();
    printf("Task #%d is now %s.\n", id, tasks[i].done ? "COMPLETED" : "PENDING");
}

static void delete_task(void) {
    list_tasks(0, NULL);
    if (!ntasks) return;
    int id = read_int("\nTask ID to delete (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_task(id);
    if (i < 0) { puts("Task not found."); return; }
    if (!confirm("Delete this task permanently? (y/n): ")) { puts("Cancelled."); return; }
    memmove(&tasks[i], &tasks[i + 1], (size_t)(ntasks - i - 1) * sizeof(Task));
    ntasks--;
    save_tasks();
    puts("Task deleted.");
}

static void tasks_menu(void) {
    for (;;) {
        print_header("ACADEMIC TASKS");
        puts("1. Add task");
        puts("2. View all tasks");
        puts("3. View pending tasks");
        puts("4. View completed tasks");
        puts("5. Update task (title, course, deadline, priority)");
        puts("6. Mark complete / undo");
        puts("7. Delete task");
        puts("8. Search tasks");
        puts("0. Back");
        switch (read_int("Choice: ", 0, 8)) {
            case 1: add_task(); break;
            case 2: list_tasks(0, NULL); break;
            case 3: list_tasks(1, NULL); break;
            case 4: list_tasks(2, NULL); break;
            case 5: update_task(); break;
            case 6: toggle_task(); break;
            case 7: delete_task(); break;
            case 8: {
                char kw[SHORT_LEN];
                read_required("Search keyword: ", kw, sizeof kw);
                list_tasks(0, kw);
                break;
            }
            case 0: return;
        }
    }
}

/* ============================ 6. UNIVERSITY EVENTS ======================== */

static int find_event(int id) {
    for (int i = 0; i < nevents; i++) if (events[i].id == id) return i;
    return -1;
}

static int create_event(const char *title, const char *loc, Date d, const char *tm) {
    Event e;
    memset(&e, 0, sizeof e);
    e.id = next_event_id++;
    snprintf(e.title, sizeof e.title, "%s", title);
    snprintf(e.location, sizeof e.location, "%s", loc);
    e.date = d;
    snprintf(e.time, sizeof e.time, "%s", tm);
    GROW(events, nevents, cevents, Event);
    events[nevents++] = e;
    sort_events();
    save_events();
    return e.id;
}

/* upcoming_only: 1 = show only events from today onwards */
static void list_events(int upcoming_only) {
    Date today = today_date();
    int shown = 0;
    for (int i = 0; i < nevents; i++) {
        Event *e = &events[i];
        if (upcoming_only && date_cmp(e->date, today) < 0) continue;
        char ds[16], lab[24];
        date_str(e->date, ds, sizeof ds);
        relative_label(e->date, lab, sizeof lab);
        if (!shown) {
            printf("\n %-4s %-11s %-9s %-34s %-18s %s\n", "ID", "Date", "Time", "Event", "Location", "When");
            puts(" ---------------------------------------------------------------------------------------");
        }
        printf(" %-4d %-11s %-9s %-34.34s %-18.18s %s\n", e->id, ds, e->time, e->title, e->location, lab);
        shown++;
    }
    if (!shown) puts("\n  No events to show.");
}

static void add_event(void) {
    char title[TITLE_LEN], loc[SHORT_LEN], tm[16];
    Date d;
    print_header("ADD EVENT");
    read_required("Event title: ", title, sizeof title);
    read_line("Location (optional): ", loc, sizeof loc);
    if (!loc[0]) snprintf(loc, sizeof loc, "TBA");
    read_date("Date (DD-MM-YYYY): ", &d, 0);
    read_line("Time (e.g. 10:00 AM, optional): ", tm, sizeof tm);
    if (!tm[0]) snprintf(tm, sizeof tm, "TBA");
    int id = create_event(title, loc, d, tm);
    printf("Event #%d added.\n", id);
}

static void update_event(void) {
    list_events(0);
    if (!nevents) return;
    int id = read_int("\nEvent ID to update (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_event(id);
    if (i < 0) { puts("Event not found."); return; }
    Event *e = &events[i];
    char buf[TEXT_LEN];
    Date d;
    puts("Leave a field blank to keep its current value.");
    read_line("New title: ", buf, sizeof buf);
    if (buf[0]) snprintf(e->title, sizeof e->title, "%.*s", TITLE_LEN - 1, buf);
    read_line("New location: ", buf, sizeof buf);
    if (buf[0]) snprintf(e->location, sizeof e->location, "%.*s", SHORT_LEN - 1, buf);
    if (read_date("New date (DD-MM-YYYY): ", &d, 1)) e->date = d;
    read_line("New time: ", buf, sizeof buf);
    if (buf[0]) snprintf(e->time, sizeof e->time, "%.*s", 15, buf);
    sort_events();
    save_events();
    puts("Event updated.");
}

static void delete_event(void) {
    list_events(0);
    if (!nevents) return;
    int id = read_int("\nEvent ID to delete (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_event(id);
    if (i < 0) { puts("Event not found."); return; }
    if (!confirm("Delete this event permanently? (y/n): ")) { puts("Cancelled."); return; }
    memmove(&events[i], &events[i + 1], (size_t)(nevents - i - 1) * sizeof(Event));
    nevents--;
    save_events();
    puts("Event deleted.");
}

static void events_menu(void) {
    for (;;) {
        print_header("UNIVERSITY EVENTS");
        puts("1. Add event");
        puts("2. View upcoming events");
        puts("3. View all events (including past)");
        puts("4. Update event");
        puts("5. Delete event");
        puts("0. Back");
        switch (read_int("Choice: ", 0, 5)) {
            case 1: add_event(); break;
            case 2: list_events(1); break;
            case 3: list_events(0); break;
            case 4: update_event(); break;
            case 5: delete_event(); break;
            case 0: return;
        }
    }
}

/* ============================ 7. ANNOUNCEMENTS ============================ */

static int find_ann(int id) {
    for (int i = 0; i < nanns; i++) if (anns[i].id == id) return i;
    return -1;
}

static int create_announcement(const char *title, const char *cat, const char *body) {
    Announcement a;
    memset(&a, 0, sizeof a);
    a.id = next_ann_id++;
    snprintf(a.title, sizeof a.title, "%s", title);
    snprintf(a.category, sizeof a.category, "%s", cat);
    snprintf(a.body, sizeof a.body, "%s", body);
    a.posted = today_date();
    GROW(anns, nanns, canns, Announcement);
    anns[nanns++] = a;
    save_anns();
    return a.id;
}

/* Newest first. kw filters by title / body / category when non-empty. */
static void list_anns(const char *kw) {
    int shown = 0;
    for (int i = nanns - 1; i >= 0; i--) {
        Announcement *a = &anns[i];
        if (kw && kw[0] && !contains_ci(a->title, kw) && !contains_ci(a->body, kw) &&
            !contains_ci(a->category, kw))
            continue;
        char ds[16];
        date_str(a->posted, ds, sizeof ds);
        printf("\n [#%d] %s | %s | %s\n", a->id, ds, a->category, a->title);
        printf("       %.90s%s\n", a->body, strlen(a->body) > 90 ? "..." : "");
        shown++;
    }
    if (!shown) puts("\n  No announcements found.");
    else printf("\n  %d announcement(s) shown.\n", shown);
}

static void publish_announcement(void) {
    char title[TITLE_LEN], body[TEXT_LEN];
    print_header("PUBLISH ANNOUNCEMENT");
    read_required("Title: ", title, sizeof title);
    puts("Category:");
    for (int i = 0; i < NUM_CATEGORIES; i++) printf("  %d. %s\n", i + 1, CATEGORIES[i]);
    int c = read_int("Choose category: ", 1, NUM_CATEGORIES);
    read_required("Message: ", body, sizeof body);
    int id = create_announcement(title, CATEGORIES[c - 1], body);
    printf("Announcement #%d published.\n", id);
}

static void read_announcement(void) {
    int id = read_int("Announcement ID (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_ann(id);
    if (i < 0) { puts("Announcement not found."); return; }
    char ds[16];
    date_str(anns[i].posted, ds, sizeof ds);
    printf("\n%s  [%s]  posted %s\n\n%s\n", anns[i].title, anns[i].category, ds, anns[i].body);
}

static void delete_announcement(void) {
    list_anns(NULL);
    if (!nanns) return;
    int id = read_int("\nAnnouncement ID to delete (0 = cancel): ", 0, 1000000);
    if (!id) return;
    int i = find_ann(id);
    if (i < 0) { puts("Announcement not found."); return; }
    if (!confirm("Delete this announcement permanently? (y/n): ")) { puts("Cancelled."); return; }
    memmove(&anns[i], &anns[i + 1], (size_t)(nanns - i - 1) * sizeof(Announcement));
    nanns--;
    save_anns();
    puts("Announcement deleted.");
}

static void announcements_menu(void) {
    for (;;) {
        print_header("ANNOUNCEMENTS");
        puts("1. Publish announcement");
        puts("2. View all (newest first)");
        puts("3. Search announcements");
        puts("4. Read full announcement");
        puts("5. Delete announcement");
        puts("0. Back");
        switch (read_int("Choice: ", 0, 5)) {
            case 1: publish_announcement(); break;
            case 2: list_anns(NULL); break;
            case 3: {
                char kw[SHORT_LEN];
                read_required("Search keyword: ", kw, sizeof kw);
                list_anns(kw);
                break;
            }
            case 4: read_announcement(); break;
            case 5: delete_announcement(); break;
            case 0: return;
        }
    }
}

/* ============================ 8. DASHBOARD & SUMMARY ====================== */

static void dashboard(void) {
    Date today = today_date();
    char ds[16];
    date_str(today, ds, sizeof ds);
    print_header("DASHBOARD");
    printf("Today: %s\n", ds);

    int pending = 0, done = 0, overdue = 0, week = 0;
    for (int i = 0; i < ntasks; i++) {
        if (tasks[i].done) { done++; continue; }
        pending++;
        int diff = days_between(today, tasks[i].due);
        if (diff < 0) overdue++;
        else if (diff <= 7) week++;
    }
    int total = pending + done;
    printf("\n  Pending: %d   Completed: %d   Overdue: %d   Due within 7 days: %d\n",
           pending, done, overdue, week);
    if (total) printf("  Overall completion: %d%%\n", done * 100 / total);

    puts("\n--- PENDING TASKS SUMMARY (nearest deadline first) ---");
    if (!pending) {
        puts("  Nothing pending. Great job!");
    } else {
        Task *tmp = malloc((size_t)pending * sizeof(Task));
        if (tmp) {
            int k = 0;
            for (int i = 0; i < ntasks; i++) if (!tasks[i].done) tmp[k++] = tasks[i];
            qsort(tmp, (size_t)k, sizeof(Task), cmp_task_due);
            print_task_header();
            for (int i = 0; i < k; i++) print_task_row(&tmp[i]);
            free(tmp);
        }
    }

    puts("\n--- UPCOMING EVENTS (next 14 days) ---");
    int shown = 0;
    for (int i = 0; i < nevents; i++) {
        int diff = days_between(today, events[i].date);
        if (diff < 0 || diff > 14) continue;
        char eds[16], lab[24];
        date_str(events[i].date, eds, sizeof eds);
        relative_label(events[i].date, lab, sizeof lab);
        printf("  %s  %-9s  %-34.34s  (%s)\n", eds, events[i].time, events[i].title, lab);
        shown++;
    }
    if (!shown) puts("  No events in the next 14 days.");

    puts("\n--- LATEST ANNOUNCEMENTS ---");
    if (!nanns) puts("  No announcements yet.");
    for (int i = nanns - 1; i >= 0 && i >= nanns - 3; i--) {
        char ads[16];
        date_str(anns[i].posted, ads, sizeof ads);
        printf("  [%s] %s: %.60s\n", ads, anns[i].category, anns[i].title);
    }
}

/* ============================ 9. SMART INBOX SCANNER (BONUS) ============== */

static const char *MONTHS[12] = { "january", "february", "march", "april", "may", "june",
                                  "july", "august", "september", "october", "november", "december" };

static int month_from_word(const char *w) {
    size_t len = strlen(w);
    if (len < 3) return 0;
    for (int i = 0; i < 12; i++) {
        if (strcmp(w, MONTHS[i]) == 0) return i + 1;
        if (len == 3 && strncmp(w, MONTHS[i], 3) == 0) return i + 1;
    }
    if (strcmp(w, "sept") == 0) return 9;
    return 0;
}

/* Splits text into lowercase alphanumeric words */
static int tokenize(const char *text, char tok[][24], int maxtok) {
    int n = 0;
    size_t j = 0;
    for (const char *p = text;; p++) {
        if (isalnum((unsigned char)*p)) {
            if (j < 23) tok[n][j++] = (char)tolower((unsigned char)*p);
        } else {
            if (j > 0) {
                tok[n][j] = '\0';
                n++;
                j = 0;
                if (n >= maxtok) break;
            }
            if (!*p) break;
        }
    }
    return n;
}

/* "29" -> 29, "4th" -> 4, "abc" -> -1 */
static int tok_number(const char *t) {
    int v = 0, i = 0;
    while (isdigit((unsigned char)t[i])) { v = v * 10 + (t[i] - '0'); i++; if (i > 5) return -1; }
    if (i == 0) return -1;
    const char *rest = t + i;
    if (*rest == '\0' || !strcmp(rest, "st") || !strcmp(rest, "nd") ||
        !strcmp(rest, "rd") || !strcmp(rest, "th"))
        return v;
    return -1;
}

/* Recognizes 29-11-2026, 29/11/2026, "November 29", "29th Nov 2026", "Dec 4, 2026" */
static int find_date_in_text(const char *text, Date *out) {
    for (const char *p = text; *p; p++) {
        if (isdigit((unsigned char)*p) && (p == text || !isdigit((unsigned char)p[-1]))) {
            int a, b, c;
            if (sscanf(p, "%d%*1[-/]%d%*1[-/]%d", &a, &b, &c) == 3) {
                Date d = { a, b, c };
                if (date_valid(d)) { *out = d; return 1; }
            }
        }
    }
    char tok[MAX_TOK][24];
    int n = tokenize(text, tok, MAX_TOK);
    Date now = today_date();
    for (int i = 0; i < n; i++) {
        int m = month_from_word(tok[i]);
        if (!m) continue;
        int day = -1, yi = -1;
        int nx = (i + 1 < n) ? tok_number(tok[i + 1]) : -1;   /* "November 29"  */
        int pv = (i > 0) ? tok_number(tok[i - 1]) : -1;       /* "29th November" */
        if (nx >= 1 && nx <= 31)      { day = nx; yi = i + 2; }
        else if (pv >= 1 && pv <= 31) { day = pv; yi = i + 1; }
        if (day < 1) continue;
        int year = now.y, explicit_year = 0;
        if (yi >= 0 && yi < n) {
            int v = tok_number(tok[yi]);
            if (v >= 2000 && v <= 2100) { year = v; explicit_year = 1; }
        }
        Date d = { day, m, year };
        if (!date_valid(d)) continue;
        if (!explicit_year && days_between(now, d) < -30) {   /* probably next year */
            d.y++;
            if (!date_valid(d)) continue;
        }
        *out = d;
        return 1;
    }
    return 0;
}

/* Recognizes "10:00 AM", "14:30" ; falls back to "TBA" */
static void find_time_in_text(const char *text, char *out, size_t n) {
    snprintf(out, n, "TBA");
    for (const char *p = text; *p; p++) {
        if (isdigit((unsigned char)*p) && (p == text || !isdigit((unsigned char)p[-1]))) {
            int h, m;
            if (sscanf(p, "%d:%d", &h, &m) == 2 && h >= 0 && h <= 23 && m >= 0 && m <= 59) {
                const char *q = p;
                while (isdigit((unsigned char)*q)) q++;
                q++;
                while (isdigit((unsigned char)*q)) q++;
                while (*q == ' ') q++;
                char c = (char)tolower((unsigned char)q[0]);
                if ((c == 'a' || c == 'p') && tolower((unsigned char)q[1]) == 'm')
                    snprintf(out, n, "%d:%02d %s", h, m, c == 'a' ? "AM" : "PM");
                else
                    snprintf(out, n, "%02d:%02d", h, m);
                return;
            }
        }
    }
}

static int any_keyword(const char *text, const char *const *words) {
    for (int i = 0; words[i]; i++)
        if (contains_ci(text, words[i])) return 1;
    return 0;
}

/* Order matters: cancellations win over deadlines ("Due to illness ... cancelled") */
static Kind classify(const char *text) {
    static const char *const cancel[] = { "cancel", "postpone", "called off", NULL };
    static const char *const assign[] = { "assignment", "submit", "submission", "deadline",
                                          "homework", "quiz", " due ", "lab report", "project", NULL };
    static const char *const event[]  = { "symposium", "seminar", "workshop", "webinar",
                                          "orientation", "fest", "competition", "conference", NULL };
    if (any_keyword(text, cancel)) return KIND_CANCEL;
    if (any_keyword(text, assign)) return KIND_TASK;
    if (any_keyword(text, event))  return KIND_EVENT;
    return KIND_NOTICE;
}

static const char *notice_category(const char *text, Kind k) {
    if (k == KIND_CANCEL) return "Class Update";
    if (contains_ci(text, "registration")) return "Registration";
    if (contains_ci(text, "exam")) return "Exam";
    if (contains_ci(text, "course") || contains_ci(text, "class")) return "Academic";
    return "General";
}

static const char *kind_name(Kind k) {
    switch (k) {
        case KIND_TASK:   return "Assignment / deadline";
        case KIND_EVENT:  return "Campus event";
        case KIND_CANCEL: return "Class cancellation";
        default:          return "Announcement / notice";
    }
}

static int task_exists(const char *title) {
    for (int i = 0; i < ntasks; i++) if (eq_ci(tasks[i].title, title)) return 1;
    return 0;
}
static int event_exists(const char *title) {
    for (int i = 0; i < nevents; i++) if (eq_ci(events[i].title, title)) return 1;
    return 0;
}
static int ann_exists(const char *title) {
    for (int i = 0; i < nanns; i++) if (eq_ci(anns[i].title, title)) return 1;
    return 0;
}

/* raw = "Subject line\nBody text..." */
static void process_email(const char *raw) {
    char text[2048], subject[TITLE_LEN], body[TEXT_LEN];

    /* Subject = first line; body = everything after it */
    size_t sl = strcspn(raw, "\n");
    if (sl >= sizeof subject) sl = sizeof subject - 1;
    memcpy(subject, raw, sl);
    subject[sl] = '\0';
    sanitize(subject);
    trim(subject);
    const char *rest = raw[strcspn(raw, "\n")] ? raw + strcspn(raw, "\n") + 1 : "";
    snprintf(body, sizeof body, "%s", rest[0] ? rest : subject);
    sanitize(body);

    /* Padded, single-line copy for keyword matching (so " due " works) */
    snprintf(text, sizeof text, " %s ", raw);
    for (char *p = text; *p; p++) if (*p == '\n') *p = ' ';

    Kind kind = classify(text);
    Date d;
    int has_date = find_date_in_text(raw, &d);
    char tm[16];
    find_time_in_text(raw, tm, sizeof tm);

    printf("  Subject  : %s\n", subject);
    printf("  Detected : %s\n", kind_name(kind));
    if (has_date) {
        char ds[16];
        date_str(d, ds, sizeof ds);
        printf("  Date     : %s", ds);
        if (kind == KIND_EVENT) printf("  Time: %s", tm);
        puts("");
    } else {
        puts("  Date     : none found");
    }

    if (!confirm("  Add this to UniSync? (y/n): ")) { puts("  Skipped.\n"); return; }

    if (kind == KIND_TASK) {
        if (task_exists(subject)) { puts("  Already in your tasks - skipped.\n"); return; }
        if (!has_date) read_date("  No date found. Deadline (DD-MM-YYYY): ", &d, 0);
        int prio = days_between(today_date(), d) <= 3 ? 1 : 2;
        int id = create_task(subject, "From email", d, prio);
        printf("  -> Task #%d created (priority %s).\n\n", id, prio_name(prio));
    } else if (kind == KIND_EVENT) {
        if (event_exists(subject)) { puts("  Already in your events - skipped.\n"); return; }
        if (!has_date) read_date("  No date found. Event date (DD-MM-YYYY): ", &d, 0);
        int id = create_event(subject, "See email", d, tm);
        printf("  -> Event #%d added to the calendar.\n\n", id);
    } else {
        if (ann_exists(subject)) { puts("  Already in announcements - skipped.\n"); return; }
        int id = create_announcement(subject, notice_category(text, kind), body);
        printf("  -> Announcement #%d saved (%s).\n\n", id, notice_category(text, kind));
    }
}

static const char *SAMPLE_INBOX[] = {
    "Programming Assignment 3 deadline\n"
    "Please submit Assignment 3 by November 29, 2026 on the course portal.",

    "Student Research Symposium\n"
    "Join us for the annual research symposium on December 4, 2026 at 10:00 AM in the Main Auditorium.",

    "Registration reminder: Spring courses\n"
    "The registration window for Spring courses opens on 01-12-2026. Please check your advisor notes.",

    "Tomorrow's class is cancelled\n"
    "Due to faculty illness, the CSE 101 class on 29-11-2026 is cancelled."
};
#define NUM_SAMPLES 4

static void scan_pasted_email(void) {
    char raw[1500] = "", line[TEXT_LEN];
    puts("Paste the email below. First line = subject. Finish with a single '.' on its own line.");
    for (;;) {
        read_line("", line, sizeof line);
        if (strcmp(line, ".") == 0) break;
        if (strlen(raw) + strlen(line) + 2 < sizeof raw) {
            strcat(raw, line);
            strcat(raw, "\n");
        }
    }
    if (!raw[0]) { puts("Nothing to scan."); return; }
    puts("\nScanning...");
    process_email(raw);
}

static void scan_sample_inbox(void) {
    puts("\nScanning the sample inbox...\n");
    for (int i = 0; i < NUM_SAMPLES; i++) {
        printf("--- Email %d of %d ---\n", i + 1, NUM_SAMPLES);
        process_email(SAMPLE_INBOX[i]);
    }
    puts("Sample inbox processed.");
}

static void scanner_menu(void) {
    for (;;) {
        print_header("SMART INBOX SCANNER");
        puts("Reads email text, detects what it is, extracts dates, and creates");
        puts("tasks, events or announcements automatically.\n");
        puts("1. Scan the built-in sample inbox (4 emails)");
        puts("2. Paste and scan your own email");
        puts("0. Back");
        switch (read_int("Choice: ", 0, 2)) {
            case 1: scan_sample_inbox(); break;
            case 2: scan_pasted_email(); break;
            case 0: return;
        }
    }
}

/* ============================ 10. MAIN ==================================== */

int main(void) {
    load_tasks();
    load_events();
    load_anns();

    puts("==========================================================");
    puts("   UniSync - Smart Campus Companion (Academic Task Manager)");
    puts("==========================================================");

    for (;;) {
        print_header("MAIN MENU");
        puts("1. Dashboard (pending summary, upcoming deadlines & events)");
        puts("2. Academic tasks");
        puts("3. University events");
        puts("4. Announcements");
        puts("5. Smart inbox scanner (bonus)");
        puts("0. Exit");
        switch (read_int("Choice: ", 0, 5)) {
            case 1: dashboard(); break;
            case 2: tasks_menu(); break;
            case 3: events_menu(); break;
            case 4: announcements_menu(); break;
            case 5: scanner_menu(); break;
            case 0:
                free(tasks); free(events); free(anns);
                puts("Data saved. Goodbye!");
                return 0;
        }
    }
}
