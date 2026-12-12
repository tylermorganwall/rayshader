# The cloud gallery at sunset

The first column uses the original gallery lighting. The second uses the modeled sky on the evening of June 1, 2024, when the Sun was 0.5° above the western horizon at each scene center. Each pair shares its cloud density, terrain, camera, and 720 × 480 framing. Select an image to see it at full size.

| Scene | Original | Local sunset |
|---|---|---|
| Great Lakes · 864 × 576 km | [![Original Great Lakes volume](../renders/great-lakes.png)](../renders/great-lakes.png) | [![Great Lakes volume at sunset](great-lakes.png)](great-lakes.png) |
| Monterey Bay · 48 × 36 km | [![Original Monterey close-up](../renders/bay-close.png)](../renders/bay-close.png) | [![Monterey close-up at sunset](bay-close.png)](bay-close.png) |
| Monterey Bay · 144 × 108 km | [![Original Monterey Bay volume](../renders/bay-middle.png)](../renders/bay-middle.png) | [![Monterey Bay volume at sunset](bay-middle.png)](bay-middle.png) |
| Central California · 432 × 324 km | [![Original Central California volume](../renders/bay-wide.png)](../renders/bay-wide.png) | [![Central California volume at sunset](bay-wide.png)](bay-wide.png) |
| Gulf Coast · 21 pressure levels | [![Original Gulf Coast volume](../renders/gulf-volume.png)](../renders/gulf-volume.png) | [![Gulf Coast volume at sunset](gulf-volume.png)](gulf-volume.png) |
| Gulf Coast · 700 hPa slice | [![Original Gulf Coast slice](../renders/gulf-slice.png)](../renders/gulf-slice.png) | [![Gulf Coast slice at sunset](gulf-slice.png)](gulf-slice.png) |
| Gulf Coast · GOES-16 cloud tops | [![Original satellite cloud layer](../renders/gulf-satellite.png)](../renders/gulf-satellite.png) | [![Satellite cloud layer at sunset](gulf-satellite.png)](gulf-satellite.png) |
| Big Sur · 9 × 6 km | [![Original Big Sur cumulus](../renders/big-sur.png)](../renders/big-sur.png) | [![Big Sur cumulus at sunset](big-sur.png)](big-sur.png) |
| Monterey Bay · low cloud cover | [![Original Monterey cloud-cover layer](../renders/bay-cover.png)](../renders/bay-cover.png) | [![Monterey cloud-cover layer at sunset](bay-cover.png)](bay-cover.png) |

## Great Lakes from two altitudes

| Looking up toward the horizon from 3.15 km | Looking across the cloud tops from 9.75 km |
|---|---|
| [![Low evening light under the Great Lakes cloud layers](great-lakes-horizon.png)](great-lakes-horizon.png) | [![Sunlit Great Lakes cloud tops](great-lakes-cloud-tops.png)](great-lakes-cloud-tops.png) |

The perspective views look northwest across the same Great Lakes cloud volume. The camera heights are given before the gallery’s 4× vertical exaggeration. The weather examples retain the 18:00 UTC HRRR analysis and 18:01–18:04 UTC GOES scan and use the Sun’s evening position. For the Great Lakes this was 9:13 p.m. EDT, with the Sun at a bearing of 301°. Rayrender evaluates direct sunlight and scattered skylight at each cloud sample’s altitude, with 65 km atmospheric visibility. All sunset images share one exposure and tone curve. [Render script](../render.R) · [Cloud data and scene dimensions](../README.md)
