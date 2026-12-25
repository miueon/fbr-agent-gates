import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.databind.ObjectMapper;

public class NoJacksonAnnotationsMapperBusinessFieldPositive {
    private static final ObjectMapper MAPPER = new ObjectMapper();

    @JsonProperty("name")
    public String name;

    public static ObjectMapper mapper() {
        return MAPPER;
    }
}
