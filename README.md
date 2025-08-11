# 📚 On-Chain Learning Tracker

A Clarity smart contract that enables students to earn NFT certificates and fungible tokens as credentials when they complete online courses and assessments on the Stacks blockchain.

## 🌟 Features

- 🎓 **Course Creation**: Instructors can create courses with customizable rewards
- 📝 **Student Enrollment**: Students can enroll in active courses
- 🧪 **Assessments**: Create and submit assessments with scoring
- 🏆 **NFT Certificates**: Earn unique certificate NFTs upon course completion
- 🪙 **Learning Points**: Fungible token rewards for achievements
- 👤 **Student Profiles**: Track learning progress and statistics
- 📊 **Progress Tracking**: Monitor course completion and scores

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Basic understanding of Clarity smart contracts

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Deploy the contract using Clarinet

```bash
clarinet deploy
```

## 📖 Usage

### For Instructors

#### Create a Course
```clarity
(contract-call? .On-Chain-Learning-Tracker create-course 
  "Blockchain Fundamentals" 
  "Learn the basics of blockchain technology" 
  u1000 
  u100 
  true)
```

#### Create an Assessment
```clarity
(contract-call? .On-Chain-Learning-Tracker create-assessment 
  u1 
  u1 
  "Final Exam" 
  u70 
  u3)
```

#### Update Student Progress
```clarity
(contract-call? .On-Chain-Learning-Tracker update-course-progress 
  u1 
  'ST1STUDENT... 
  u75)
```

### For Students

#### Enroll in a Course
```clarity
(contract-call? .On-Chain-Learning-Tracker enroll-in-course u1)
```

#### Submit Assessment
```clarity
(contract-call? .On-Chain-Learning-Tracker submit-assessment 
  u1 
  u1 
  u85)
```

#### Complete Course
```clarity
(contract-call? .On-Chain-Learning-Tracker complete-course u1 u90)
```

### Query Functions

#### Get Course Information
```clarity
(contract-call? .On-Chain-Learning-Tracker get-course u1)
```

#### Check Student Profile
```clarity
(contract-call? .On-Chain-Learning-Tracker get-student-profile 'ST1STUDENT...)
```

#### View Learning Points Balance
```clarity
(contract-call? .On-Chain-Learning-Tracker get-learning-points-balance 'ST1STUDENT...)
```

## 🏗️ Contract Structure

### Data Types

- **Courses**: Store course metadata, instructor info, and rewards
- **Enrollments**: Track student enrollment and progress
- **Assessments**: Define course assessments with scoring criteria
- **Student Profiles**: Maintain learning statistics and achievements
- **Certificates**: NFT metadata for course completion certificates

### Tokens

- **course-certificate**: Non-fungible tokens representing course completion
- **learning-points**: Fungible tokens earned through learning activities

## 🔒 Security Features

- Owner-only functions for administrative tasks
- Instructor authorization for course management
- Enrollment verification for assessments
- Duplicate prevention for enrollments and completions

## 🎯 Error Codes

- `u100`: Owner only
- `u101`: Not found
- `u102`: Already exists
- `u103`: Unauthorized
- `u104`: Invalid input
- `u105`: Course not active
- `u106`: Already enrolled
- `u107`: Not enrolled
- `u108`: Assessment not found
- `u109`: Already completed
