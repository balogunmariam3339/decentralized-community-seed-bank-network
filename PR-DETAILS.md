## Decentralized Community Seed Bank Network

### Description
This PR introduces comprehensive smart contracts for a decentralized community seed bank network built on Stacks blockchain, enabling secure seed tracking, community formation, and collaborative agricultural practices.

### New Features

#### Seed Registry Contract (`seed-registry.clar`)
- **Comprehensive Seed Cataloging**: Full botanical classification with scientific names, families, and characteristics
- **Genetic Information Management**: Track genetic markers, traits, and disease resistance
- **Provenance Tracking**: Complete breeding history and certification information
- **Seasonal Availability**: Track planting and harvest seasons with quality metrics
- **Viability Testing**: Germination rate tracking with test dates and storage methods
- **Heritage Variety Conservation**: Special tracking for rare and heritage seed varieties
- **Quality Scoring System**: 1-10 scale quality assessment with verification dates

#### Community Network Contract (`community-network.clar`)
- **Community Formation**: Register and manage local seed bank communities
- **Seed Exchange System**: Peer-to-peer seed trading with rating and feedback
- **Collaborative Projects**: Multi-community agricultural projects with resource coordination
- **Member Management**: Role-based permissions and contribution tracking
- **Reputation System**: Community and individual reputation scoring
- **Exchange Lifecycle**: Complete workflow from pending to completed exchanges
- **Project Coordination**: Timeline tracking and progress updates

### Technical Implementation
- **1025+ lines of Clarity code** across both contracts
- **Advanced data modeling** with seed genetics, provenance, and community structures
- **Comprehensive error handling** with 16+ specific error codes per contract
- **Complex validation logic** for seasons, quality scores, and exchange types
- **Multi-dimensional tracking** for seasonal availability and community interactions

### Contract Features
- No cross-contract dependencies for simplified deployment
- Extensive read-only functions for data querying
- Scalable architecture supporting 200+ seeds per user and 20+ communities
- Built-in conservation tracking for heritage varieties
- Advanced seasonal planning with availability forecasting

### Agricultural Features
- **Biodiversity Conservation**: Heritage variety tracking and preservation
- **Genetic Diversity**: Comprehensive genetic marker and trait management
- **Sustainable Practices**: Organic certification and GMO-free verification
- **Community Collaboration**: Multi-community project coordination
- **Knowledge Sharing**: Experience and resource sharing between communities

### Testing Status
- ✅ All contracts pass `clarinet check` validation
- ✅ Syntax and type checking completed
- ✅ Warning analysis completed (52 expected warnings for user input handling)

### Files Modified
- `contracts/seed-registry.clar` - New contract (480+ lines)
- `contracts/community-network.clar` - New contract (545+ lines)
- `tests/seed-registry.test.ts` - Test scaffolding
- `tests/community-network.test.ts` - Test scaffolding
- `Clarinet.toml` - Updated configuration

This implementation provides a comprehensive foundation for a decentralized agricultural network focused on seed preservation, community building, and sustainable farming practices.
