# testing S4 class

setClass("course",
         representation(
           segment="character",
           students="numeric")
)

course <- function(s1,s2) {
  aResult <- new("course", segment=s1, students=s2)
  return(aResult)
}

# n
setGeneric(
  "Course_Summary",
  function(anObj){
    standardGeneric("Course_Summary")
  }
)

setMethod("Course_Summary","course", # (1) name of fnc, (2) argmunet classes for which the method applies(slots segments and students), (3) actual function
function(anObj){
  segments <- slot(anObj,"students")
  cat("Total number of students: ",sum(anObj@students),"\n")
  aResult <- data.frame(segment=anObj@segment,students=anObj@students)
  return(aResult)
}
)

setGeneric(
  "Add_Course",
  function(anObj, aNewObj) {
    standardGeneric("Add_Course")
  }
)

setMethod("Add_Course","course",
          function(anObj, aNewObj){
            anIndex <- length(anObj@students)
            anObj@segment <- append(anObj@segment, aNewObj@segment, anIndex)
            anObj@students <- append(anObj@students, aNewObj@students, anIndex)
            return(anObj)
          }
)

# Generate objects of class course
fall_courses <- course("DATA710_FALL",20) # Create an object of class course using constructor function course (class course has slots segment(character) and students(numeric))
winter_courses <- course("DATA710_WINTER",27) 
spring_courses <- course("DATA710_SPRING",25)

DavenportDS_Program <- fall_courses
DavenportDS_Program <- Add_Course(DavenportDS_Program, winter_courses)
DavenportDS_Program <- Add_Course(DavenportDS_Program, spring_courses)

totalSummary <- Course_Summary(DavenportDS_Program)
totalSummary

#---------------------------#
# Create an inherited class #
#---------------------------#

setClass("New_School",                             # Class Name
         contains="course",                        # Parent Class
         representation(teacher="character"))      # New object to add

new_course <- new("New_School", segment="DATA755", students=54, teacher="Daniel") # a new object of class New_school

# Test
new_course
class(new_course)
Course_Summary(new_course)
str(new_course)

setGeneric(
  "School_Summary",
  function(anObj){
    standardGeneric("School_Summary")
  }
)

setMethod("School_Summary","New_School", # (1) name of fnc, (2) argmunet classes for which the method applies(slots segments and students), (3) actual function
          function(anObj){
            cat("Total number of students: ",sum(anObj@students),"\n")
            aResult <- data.frame(segment=anObj@segment,students=anObj@students, teacher=anObj@teacher)
            return(aResult)
          }
)

School_Summary(new_course)
Course_Summary(new_course)
School_Summary(DavenportDS_Program) # error as DavenportDS_Program is of class course and School_Summary cant handle course objects



?setGeneric
