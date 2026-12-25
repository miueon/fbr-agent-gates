import com.fasterxml.jackson.annotation.JsonProperty;

public class NoJacksonAnnotationsImportPositive {
    @JsonProperty("name")
    public String name;
}
