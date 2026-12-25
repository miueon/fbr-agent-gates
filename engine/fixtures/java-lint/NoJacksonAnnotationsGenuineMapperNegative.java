import com.fasterxml.jackson.annotation.JsonAutoDetect;
import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.databind.ObjectMapper;

@JsonAutoDetect(fieldVisibility = JsonAutoDetect.Visibility.ANY)
public class NoJacksonAnnotationsGenuineMapperNegative {
    private static final ObjectMapper MAPPER = new ObjectMapper();

    @JsonProperty("mapper")
    private ObjectMapper delegate;

    public ObjectMapper delegate() {
        return delegate;
    }

    public static ObjectMapper mapper() {
        return MAPPER;
    }
}
