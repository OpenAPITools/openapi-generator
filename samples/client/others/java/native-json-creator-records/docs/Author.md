

# Author

## oneOf schemas
* [ServiceAuthor](ServiceAuthor.md)
* [UserAuthor](UserAuthor.md)

## Example
```java
// Import classes:
import org.openapitools.client.model.Author;
import org.openapitools.client.model.ServiceAuthor;
import org.openapitools.client.model.UserAuthor;

public class Example {
    public static void main(String[] args) {
        Author exampleAuthor = new Author();

        // create a new ServiceAuthor
        ServiceAuthor exampleServiceAuthor = new ServiceAuthor();
        // set Author to ServiceAuthor
        exampleAuthor.setActualInstance(exampleServiceAuthor);
        // to get back the ServiceAuthor set earlier
        ServiceAuthor testServiceAuthor = (ServiceAuthor) exampleAuthor.getActualInstance();

        // create a new UserAuthor
        UserAuthor exampleUserAuthor = new UserAuthor();
        // set Author to UserAuthor
        exampleAuthor.setActualInstance(exampleUserAuthor);
        // to get back the UserAuthor set earlier
        UserAuthor testUserAuthor = (UserAuthor) exampleAuthor.getActualInstance();
    }
}
```


