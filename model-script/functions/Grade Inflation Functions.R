facultyGenerate<-function(nFaculty,accuracy=1,upset=0,inequity=0){
  
  #Generate faculty with random tendency to inflate grades
  faculty<-data.frame("ID"=1:nFaculty,"inflate"=runif(nFaculty,0,1))
  
  #A weight vector to reflect the degree to which faculty utility derives from accurately assessing mastery
  faculty$accuracy<-accuracy
  
  #A weight vector to reflect the degree to which faculty utility derives from minimizing student upset at receiving low grades
  faculty$upset<-upset
  
  #A weight vector to reflect the degree to which faculty utility derives from minimizing inequity in grades across calsses
  faculty$inequity<-inequity
  
  return(faculty)
}



#Generate "classes" of students for each faculty
studentGenerate<-function(faculty,distribution="normal"){
  
  #If the distribution is normal...
  if(distribution=="normal"){
    
    #Loop through faculty...
    students<-lapply(1:nrow(faculty),function(x)
      
      #And generate each faculty a class of students of random size n
      #whose mastery of material after education is normally distributed
      rnorm(sample(c(60,100,300,700),1),
            70,
            10)
      
    )
  }
  
  
  
  #If the distribution is uniform...
  if(distribution=="uniform"){
    
    #Loop through faculty...
    students<-lapply(1:nrow(faculty),function(x)
      
      #And generate each faculty a class of students of random size n
      #whose mastery of material after education is uniformly distributed
      runif(sample(c(60,100,300,700),1),
            0,
            100)
    )
  }
  
  
  
  #If the distribution is skewed...
  if(distribution=="skewed"){
    
    #Loop through faculty...
    students<-lapply(1:nrow(faculty),function(x)
      
      #And generate each faculty a class of students of random size n
      #whose mastery of material after education is left-skewed
      100*rbeta(sample(c(60,100,300,700),1),
                10,
                1)
    )
  }
  
  students<-lapply(students,function(x)
    ifelse(x>100,100,
           ifelse(x<0,0,x))
  )
  
  return(students)
}



#A function to generate student grades
#given mastery observations and faculty grading functions
grade<-function(gradeInflate,class){
  
  #Generate faculty observations of student mastery that are correlated r = masteryObservability with true mastery
  #These are intended to represent evidence of students' mastery of the course material *after* instruction
  observations<-as.numeric(scale(class+rnorm(length(class),0,sqrt(var(class)/masteryObservability^2 - var(class)))))
  
  #Scale to a grade-ish distribution
  observations<-(observations*10)+70
  observations<-ifelse(observations>100,100,
                       ifelse(observations<0,0,observations))
  
  #Generate grades according to observations of study mastery and faculty grade inflation tendency
  #To the extent that faculty tend toward grade inflation, they base their grades less on observations of student mastery and more on draws from a random high grade distribution centered on M = 90 and SD = 10
  grades<-(rnorm(length(observations),90,10)*as.numeric(gradeInflate)) + (observations*as.numeric(1-gradeInflate))
  
  #Constrain to 0-100
  grades<-ifelse(grades>100,100,
                 ifelse(grades<0,0,grades))
  
  #Output grades
  return(grades)
}


#A function to compute faculty utility given their grade distribution and concerns
utility<-function(facultyInflate,facultyConcerns,facultyClass,allGrades){
  
  #Compute grades given the faculty's class and tendency toward grade inflation
  grades<-grade(facultyInflate,facultyClass)
  
  #Compute the faculty's utility
  #Faculty gain (negative) utility proportional to:
  #The SS between grades given and students' actual ability, to the extent they are concerned about accuracy
  #The difference between students' grades and the next grade category, to the extent they are concerned about student upset
  #The extent to which their average grade falls below the department's average grade, multiplied across students, to the extent that they are concerned about inequity
  utility<-sqrt(sum((grades-facultyClass)^2))*facultyConcerns$accuracy+
    sum((10*ceiling(grades/10))-grades)*facultyConcerns$upset+
    length(grades)*max(c(0,(mean(unlist(allGrades))-mean(grades))))*facultyConcerns$inequity
  
  #Return utility
  return(utility)
  
}



#A function that calibrates faculty tendency toward grade inflation
calibrate<-function(faculty,students,allGrades){
  
  #Loop through faculty
  for(f in 1:nrow(faculty)){
    
    #Find the grade inflation tendency that optimizes faculty utility functions
    optimize<-optim(faculty[f,2],function(x)
      utility(x,faculty[f,3:5],students[[f]],allGrades[-f]),
      method="Brent",
      lower=0,
      upper=1
    )
    
    #Update the grade inflation tendencies of faculty
    faculty[f,2]<-c(optimize$par)
  }
  
  #Output the faculty
  return(faculty)
}